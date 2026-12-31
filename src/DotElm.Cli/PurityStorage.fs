/// Metadata proofs for static storage. None of these checks reads a foreign field's value.
module internal DotElm.Cli.PurityStorage

open System
open System.Reflection
open System.Reflection.Emit
open System.Runtime.CompilerServices
open Microsoft.FSharp.Core
open DotElm.Cli.Instructions

let private declared = BindingFlags.Public ||| BindingFlags.NonPublic ||| BindingFlags.DeclaredOnly
let private instance = declared ||| BindingFlags.Instance
let private all = instance ||| BindingFlags.Static
let private fsharp = typeof<int list>.Assembly

let private definition (kind: Type) = if kind.IsGenericType then kind.GetGenericTypeDefinition() else kind

let private shape (kind: Type) =
    kind.GetCustomAttributesData()
    |> Seq.tryPick (fun attribute ->
        if attribute.AttributeType = typeof<CompilationMappingAttribute> then
            Some(
                enum<SourceConstructFlags> (unbox<int> attribute.ConstructorArguments[0].Value)
                &&& SourceConstructFlags.KindMask
            )
        else
            None)

let private collection (kind: Type) =
    let root = definition kind
    root = typedefof<_ list> || root = typedefof<Map<_, _>> || root = typedefof<Set<_>>

let private instructions (method: MethodBase) =
    let body = method.GetMethodBody()
    if isNull body then [] else decode (body.GetILAsByteArray())

let private methods (kind: Type) = seq {
    yield! kind.GetConstructors all |> Seq.cast<MethodBase>
    yield! kind.GetMethods all |> Seq.cast<MethodBase>
}

let private fieldKey (field: FieldInfo) = field.Module.ModuleVersionId, field.MetadataToken

let private changedFields = ConditionalWeakTable<Assembly, StrongBox<Set<Guid * int>>>()

/// Whether only the constructors of its class write this field, though it isn't marked as read-only: so it is for what
/// a class of C# or F# keeps of its constructor's parameters. Somebody else's code could write one that it can see.
let private isWrittenOnce (field: FieldInfo) =
    let written (method: MethodBase) =
        let code = instructions method |> List.toArray
        code
        |> Seq.indexed
        |> Seq.choose (fun (position, instruction) ->
            // A method of a number is called with its address and doesn't change it. Its arguments can come between.
            let rec isRead next =
                if next >= code.Length then
                    false
                elif code[next].Code = OpCodes.Ldstr then
                    isRead (next + 1)
                elif code[next].Code <> OpCodes.Call then
                    false
                else
                    let called = methodAt method code[next].Token
                    if called.IsStatic then
                        called.GetParameters().Length = 0 && isRead (next + 1)
                    else
                        called.DeclaringType.IsPrimitive
            if
                instruction.Code = OpCodes.Stfld || instruction.Code = OpCodes.Ldflda && not (isRead (position + 1))
            then
                let changed = fieldAt method instruction.Token
                let isOwn = method.IsConstructor && changed.DeclaringType = method.DeclaringType
                if isOwn && instruction.Code = OpCodes.Stfld then None else Some(fieldKey changed)
            else
                None)
    let read (part: Assembly) = part.GetTypes() |> Seq.collect methods |> Seq.collect written |> Set.ofSeq |> StrongBox
    (field.IsPrivate || field.IsAssembly)
    && not (changedFields.GetValue(field.DeclaringType.Assembly, read).Value.Contains(fieldKey field))

let rec private immutable exactType seen (kind: Type) =
    if kind.IsPrimitive || kind.IsEnum || kind = typeof<string> || kind = typeof<decimal> then
        true
    // Elm's own values never change.
    elif kind.Assembly = typeof<DotElm.ElmValue>.Assembly || kind.Assembly = typeof<DotElm.Core.Failure>.Assembly then
        not kind.IsGenericType
        || definition kind = typedefof<DotElm.Fn<_, _>>
        || kind.GetGenericArguments() |> Array.forall (fun part -> part.IsGenericParameter || immutable false seen part)
    // A function has no state to change: one that keeps some is told where it is made.
    elif typeof<Delegate>.IsAssignableFrom kind || definition kind = typedefof<FSharpFunc<_, _>> then
        true
    elif kind.IsInterface || kind.IsArray || kind.IsByRef || kind.IsPointer || kind.IsGenericParameter then
        false
    elif Set.contains kind.AssemblyQualifiedName seen then
        kind.IsSealed || kind.IsValueType || shape kind = Some SourceConstructFlags.SumType
    elif Set.count seen >= 32 then
        false
    else
        let seen = Set.add kind.AssemblyQualifiedName seen
        if collection kind || definition kind = typedefof<DotElm.ElmList<_>> then
            kind.GetGenericArguments() |> Array.forall (immutable false seen)
        elif shape kind = Some SourceConstructFlags.SumType then
            let flags = BindingFlags.Public ||| BindingFlags.NonPublic
            Microsoft.FSharp.Reflection.FSharpType.GetUnionCases(kind, flags)
            |> Array.forall (fun case ->
                case.GetFields() |> Array.forall (fun field -> immutable false seen field.PropertyType))
        else
            let rec fields (owner: Type) =
                if isNull owner then
                    true
                else
                    let generatedRecord = shape owner = Some SourceConstructFlags.RecordType
                    let slots =
                        owner.GetFields instance
                        |> Array.forall (fun field ->
                            (field.IsInitOnly || generatedRecord || isWrittenOnce field)
                            && immutable false seen field.FieldType)
                    let setters = generatedRecord && (owner.GetProperties instance |> Array.exists _.CanWrite)
                    slots && not setters && fields owner.BaseType
            // Nobody makes another class of a tuple.
            let isTuple = typeof<ITuple>.IsAssignableFrom kind && kind.Assembly = typeof<ITuple>.Assembly
            (exactType || kind.IsSealed || kind.IsValueType || isTuple) && fields kind

/// F# keeps the values of a file in a class of its own, which the initializers of that file's classes fill too.
let isStartup (kind: Type) =
    not (isNull kind)
    && not (isNull kind.Namespace)
    && kind.Namespace.StartsWith("<StartupCode$", StringComparison.Ordinal)

/// Set by F# when the values of a file are there. Reading it only checks that they are not used too early.
let isStartupMark (field: FieldInfo) = field.Name.StartsWith("init@", StringComparison.Ordinal)

/// Whether an initializer fills more than one field, so that what it does need not be for the one that is read.
let fillsSeveral (initializer: MethodBase) =
    instructions initializer
    |> List.filter (fun instruction -> instruction.Code = OpCodes.Stsfld || instruction.Code = OpCodes.Ldsflda)
    |> List.map (fun instruction -> fieldAt initializer instruction.Token)
    |> List.filter (isStartupMark >> not)
    |> List.distinct
    |> List.length > 1

type private Stored =
    | NewObject of Type
    | NewDelegate of MethodBase
    | NullReference
    | Zero
    | Other

type StableValue =
    | KnownType of Type
    | KnownDelegate of MethodBase
    | AlwaysNull
    | AlwaysFalse

let private allocation initializer (code: Instruction array) straightLine position =
    let previous = code[position - 1]
    let kind = (methodAt initializer previous.Token).DeclaringType
    // A delegate built from a static method and a null target cannot carry a capture or change its target.
    if
        straightLine
        && position >= 3
        && typeof<Delegate>.IsAssignableFrom kind
        && code[position - 3].Code = OpCodes.Ldnull
        && code[position - 2].Code = OpCodes.Ldftn
    then
        let target = methodAt initializer code[position - 2].Token
        if target.IsStatic then NewDelegate target else Other
    else
        NewObject kind

let private stores (field: FieldInfo) =
    let initializer = field.DeclaringType.TypeInitializer
    if isNull initializer then
        []
    else
        let body = initializer.GetMethodBody()
        if isNull body then
            [ Other ]
        else
            let code = instructions initializer |> List.toArray
            let destinations =
                [
                    for instruction in code do
                        yield! instruction.Destinations
                    for clause in body.ExceptionHandlingClauses do
                        yield clause.HandlerOffset
                        if clause.Flags = ExceptionHandlingClauseOptions.Filter then yield clause.FilterOffset
                ]
                |> Set.ofList
            let writesByAddress =
                code
                |> Array.exists (fun instruction ->
                    instruction.Code = OpCodes.Ldsflda && fieldAt initializer instruction.Token = field)
            if writesByAddress then
                [ Other ]
            else
                let straightLine = destinations.IsEmpty
                [
                    for position in 1 .. code.Length - 1 do
                        let store, previous = code[position], code[position - 1]
                        if store.Code = OpCodes.Stsfld && fieldAt initializer store.Token = field then
                            if destinations.Contains store.Offset then
                                yield Other
                            elif previous.Code = OpCodes.Newobj then
                                yield allocation initializer code straightLine position
                            elif previous.Code = OpCodes.Ldnull then
                                yield NullReference
                            elif previous.Code = OpCodes.Ldc_I4_0 then
                                yield Zero
                            else
                                yield Other
                ]

let rec private outermost (kind: Type) = if kind.IsNested then outermost kind.DeclaringType else kind

// Taking the address can also write the field. Ignore only initialization of this very instantiation.
let private outsideInitializer method =
    instructions method
    |> Seq.choose (fun instruction ->
        if instruction.Code <> OpCodes.Stsfld && instruction.Code <> OpCodes.Ldsflda then
            None
        else
            let field = fieldAt method instruction.Token
            if method.Name = ConstructorInfo.TypeConstructorName && field.DeclaringType = method.DeclaringType then
                None
            else
                Some(fieldKey field))

let private cachedReceiver caller (cache: FieldInfo) (load: Instruction) targetToken =
    let owner = cache.DeclaringType
    let target = methodAt caller targetToken
    if load.Code = OpCodes.Ldnull then
        owner.Name = "<>O" && target.IsStatic
    elif
        load.Code = OpCodes.Ldsfld
        && owner = target.DeclaringType
        && (owner.Name = "<>c" || owner.Name.StartsWith("<>c__", StringComparison.Ordinal))
        && cache.Name.StartsWith("<>9__", StringComparison.Ordinal)
    then
        let singleton = fieldAt caller load.Token
        singleton.DeclaringType = owner && singleton.FieldType = owner && singleton.IsInitOnly
    else
        false

// A captureless callback can be cached on first use. Analyze the miss path: it constructs the same
// function as a hit and keeps the callback visible to the walk.
let delegateCacheOffsets caller (code: Instruction array) =
    [
        for position in 0 .. code.Length - 10 do
            let at distance = code[position + distance]
            let has distance opcode = (at distance).Code = opcode
            if
                has 0 OpCodes.Ldsfld
                && has 1 OpCodes.Dup
                && (has 2 OpCodes.Brtrue || has 2 OpCodes.Brtrue_S)
                && has 3 OpCodes.Pop
                && has 5 OpCodes.Ldftn
                && has 6 OpCodes.Newobj
                && has 7 OpCodes.Dup
                && has 8 OpCodes.Stsfld
                && (at 2).Destinations = [ (at 9).Offset ]
            then
                let cache = fieldAt caller (at 0).Token
                if
                    cache.DeclaringType.IsDefined(typeof<CompilerGeneratedAttribute>, false)
                    && cache = fieldAt caller (at 8).Token
                    && typeof<Delegate>.IsAssignableFrom cache.FieldType
                    && cachedReceiver caller cache (at 4) (at 5).Token
                then
                    yield (at 0).Offset
                    yield (at 8).Offset
    ]
    |> Set.ofList

let private assemblyWrites = ConditionalWeakTable<Assembly, StrongBox<Set<Guid * int>>>()

let private neverReassigned (field: FieldInfo) =
    let owner = field.DeclaringType
    let assembly = owner.Assembly
    let friend =
        assembly.GetCustomAttributesData()
        |> Seq.exists (fun attr -> attr.AttributeType = typeof<InternalsVisibleToAttribute>)
    let family = field.IsFamily || field.IsFamilyOrAssembly
    let key = fieldKey field
    if not field.IsPrivate && ((definition owner).IsVisible && (field.IsPublic || family) || friend) then
        false
    elif moduleInitializer field.Module <> Ok None then
        false
    elif field.IsPrivate then
        let rec nest (kind: Type) = seq {
            yield kind
            for child in kind.GetNestedTypes declared do
                yield! nest child
        }
        outermost owner |> nest |> Seq.collect methods |> Seq.collect outsideInitializer |> Seq.contains key |> not
    else
        let read (part: Assembly) =
            part.GetTypes() |> Seq.collect methods |> Seq.collect outsideInitializer |> Set.ofSeq |> StrongBox
        not (assemblyWrites.GetValue(assembly, read).Value.Contains key)

let private cache =
    ConditionalWeakTable<Type, System.Collections.Concurrent.ConcurrentDictionary<int, StableValue option>>()

let stableValue (field: FieldInfo) =
    let find _ =
        let declaredType = field.FieldType
        if declaredType.IsInterface || declaredType.IsArray then
            None
        else
            let assigned = lazy (stores field |> List.distinct)
            let actual =
                if declaredType.IsSealed || declaredType.IsValueType then
                    Some declaredType
                else
                    match assigned.Value with
                    | [ NewObject kind ] -> Some kind
                    | _ -> None
            let trustedEmpty =
                // The persistent collections' own singleton has no elements, whatever the element types are.
                (declaredType.Assembly = fsharp
                 && collection declaredType
                 && field.DeclaringType = declaredType
                 && (field.Name = "empty" || field.Name = "_unique_Empty"))
                || definition declaredType = typedefof<DotElm.ElmList<_>>
                   && field.DeclaringType = declaredType
                   && field.Name = "Empty"
            let stable = field.IsInitOnly || neverReassigned field
            if not stable then
                None
            elif not declaredType.IsValueType && (assigned.Value |> List.forall ((=) NullReference)) then
                Some AlwaysNull
            elif declaredType = typeof<bool> && (assigned.Value |> List.forall ((=) Zero)) then
                Some AlwaysFalse
            else
                match assigned.Value with
                | [ NewDelegate method ] -> Some(KnownDelegate method)
                | _ ->
                    actual
                    |> Option.filter (fun kind -> trustedEmpty || immutable true Set.empty kind)
                    |> Option.map KnownType
    let fields = cache.GetValue(field.DeclaringType, fun _ -> System.Collections.Concurrent.ConcurrentDictionary())
    fields.GetOrAdd(field.MetadataToken, Func<int, StableValue option> find)

/// Whether an object of exactly this class can be another one, or become another one, though it was made of the same.
let canChange (kind: Type) =
    // What has items becomes a list of Elm, so nobody sees the object itself.
    let hasItems = kind.IsArray || typeof<System.Collections.IEnumerable>.IsAssignableFrom kind
    not (kind.IsValueType || hasItems || typeof<Delegate>.IsAssignableFrom kind) && not (immutable true Set.empty kind)
