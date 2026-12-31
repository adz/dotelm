/// Read a .NET method without running it. Unread code and unresolved aliases are not evidence of purity.
module DotElm.Cli.Purity

open System
open System.Collections.Generic
open System.Reflection
open System.Reflection.Emit
open System.Runtime.CompilerServices
open DotElm.Cli.Instructions

[<RequireQualifiedAccess>]
type Answer =
    | Pure
    | NotPure of path: string list * reason: string
    | NotKnown of path: string list * reason: string

let internal notPureCode = "B002"
let internal notKnownCode = "B003"
let internal describe path why = String.concat " → " path + ": " + why

let private uses (methods: string list) name = List.contains name methods

type private Value =
    | Unknown
    | Null
    | Integer of int
    | Text
    | Local of exact: Type option
    | Argument of Type option
    | StaticSlot of field: string
    | StaticValue of Type
    | ReadOnlyAddress
    | InvariantCulture
    | Utf8
    | StructuralComparer of Type
    | AddressOfMethod of MethodBase
    | Closure of MethodBase * receiver: Value
    | FreshWithCallbacks of Type * callbacks: Value list
    | ResultFrom of MethodBase * Value list

let private effect method arguments =
    let kind = function
        | Null -> PurityEffects.Null
        | Integer value -> PurityEffects.Constant value
        | Argument _ -> PurityEffects.Caller
        | _ -> PurityEffects.Other
    PurityEffects.find method (List.map kind arguments)

let private core = typeof<obj>.Assembly
let private charSpan = core.GetType("System.ReadOnlySpan`1", true).MakeGenericType(typeof<char>)
let private fsharp = typeof<int list>.Assembly
let private scalar (kind: Type) = kind.IsPrimitive || kind = typeof<string> || kind = typeof<decimal>

let private isKnownFSharp (method: MethodBase) =
    let owner = method.DeclaringType
    match owner.FullName, method.Name with
    // Localized exception messages are part of throwing, not an effect on the success path.
    | "Microsoft.FSharp.Core.LanguagePrimitives+ErrorStrings", name -> name.StartsWith "get_"
    // The table caches built-in comparisons. Object and user types can run user-defined comparisons instead.
    | "Microsoft.FSharp.Core.LanguagePrimitives", "FastGenericComparerFromTable"
    // For scalars the cached type flags depend only on the closed runtime type, not on custom attributes.
    | "Microsoft.FSharp.Core.LanguagePrimitives+IntrinsicFunctions", "getTypeInfo" ->
        method.IsGenericMethod && (method.GetGenericArguments() |> Array.forall scalar)
    | _ -> false

let private isKnownText (method: MethodBase) =
    let parameters = method.GetParameters() |> Array.map _.ParameterType
    // These paths copy, split or compare text using runtime allocation and vectorized memory operations.
    match method.Name with
    | "Concat" ->
        parameters.Length > 0 && (parameters |> Array.forall (fun kind -> kind = charSpan || kind = typeof<string>))
    | "EqualsHelper" -> parameters = [| typeof<string>; typeof<string> |]
    | "Split" -> parameters = [| typeof<char[]>; typeof<StringSplitOptions> |]
    | "FastAllocateString" | "get_Chars" -> parameters = [| typeof<int> |]
    | _ -> false

let private exceptionData (method: MethodBase) =
    // Formatting an arbitrary object can invoke its ToString, including when preparing an exception.
    let data (kind: Type) = scalar kind || kind.IsEnum
    (method.GetParameters() |> Array.forall (fun parameter -> data parameter.ParameterType))
    && (not method.IsGenericMethod || (method.GetGenericArguments() |> Array.forall data))

/// Read managed bodies unless a runtime intrinsic or private cache has a narrower contract than its IL shows.
let private isKnownPure (method: MethodBase) =
    let owner, name = method.DeclaringType, method.Name
    // The runtime's invariant culture and sealed UTF-8 decoder give the same answer on every call.
    if owner = typeof<Globalization.CultureInfo> && name = "get_InvariantCulture"
       || owner = typeof<Globalization.NumberFormatInfo> && name = "get_InvariantInfo"
       || owner.Assembly = core && owner.FullName = "System.Globalization.CultureData" && name = "get_Invariant"
       || owner = typeof<Text.Encoding> && name = "get_UTF8" then true
    // Resource lookup and helpers that only prepare or throw runtime exceptions.
    elif owner.Assembly = core &&
         (owner.FullName = "System.SR" && not method.IsConstructor || owner.FullName = "System.ThrowHelper"
          || typeof<ArgumentException>.IsAssignableFrom owner && name.StartsWith "Throw") then
        exceptionData method
    // The char-span indexer calculates an interior address; it does not write.
    elif owner = charSpan && name = "get_Item" then true
    // Byref arithmetic does not access memory. Using the resulting address is a separate instruction.
    elif owner = typeof<Unsafe> && name = "Add" then
        let parameters = method.GetParameters()
        parameters.Length = 2 && parameters[0].ParameterType.IsByRef && method.IsGenericMethod
    // The char specializations copy text. The other branch in their shared IL formats a type name.
    elif not (isNull owner) && owner.Assembly = typeof<obj>.Assembly && owner.IsGenericType && name = "ToString" then
        let kind = owner.GetGenericTypeDefinition().FullName
        uses [ "System.ReadOnlySpan`1"; "System.Span`1" ] kind && owner.GetGenericArguments() = [| typeof<char> |]
        && method.GetParameters().Length = 0
    // Immutable text intrinsics allocate storage or read a character with a bounds check, like array indexing.
    elif owner = typeof<string> then isKnownText method
    // Decimal division uses unsafe reinterpretation of its local operands and private numeric tables.
    elif owner = typeof<decimal> && name = "op_Division" then true
    elif owner.Assembly = fsharp then isKnownFSharp method
    elif owner = typeof<Math> || owner = typeof<MathF> then
        isNull (method.GetMethodBody()) && uses [
            "Acos"; "Acosh"; "Asin"; "Asinh"; "Atan"; "Atanh"; "Atan2"; "Cbrt"; "Ceiling"; "Cos"; "Cosh"
            "Exp"; "Floor"; "FusedMultiplyAdd"; "Log"; "Log2"; "Log10"; "Pow"; "Sin"; "SinCos"; "Sinh"; "Sqrt"
            "Tan"; "Tanh"; "Truncate"
        ] name
    else false

let private knownWithValues (method: MethodBase) values =
    let owner = method.DeclaringType
    match values with
    // The shared decoder is read-only, with the built-in replacement fallback. An arbitrary Encoding is not.
    | Utf8 :: _ ->
        owner.Assembly = core && method.Name = "GetString"
        && uses [ "System.Text.Encoding"; "System.Text.UTF8Encoding"; "System.Text.UTF8Encoding+UTF8EncodingSealed" ]
                owner.FullName
    | StructuralComparer key :: _ -> owner = typedefof<IComparer<_>>.MakeGenericType(key) && method.Name = "Compare"
    | [ InvariantCulture ] -> owner = typeof<Globalization.NumberFormatInfo> && method.Name = "GetInstance"
    // A number format provider can call user code or use the current culture. This one does neither.
    | [ _; InvariantCulture ] | [ _; _; InvariantCulture ] ->
        (owner.IsPrimitive || owner = typeof<decimal>) && method.Name = "ToString"
        && (method.GetParameters() |> Array.tryLast |> Option.exists (fun parameter ->
            parameter.ParameterType = typeof<IFormatProvider>))
    | _ -> false

let private unread (method: MethodBase) =
    let owner = method.DeclaringType
    if not (isNull owner) && (owner = typeof<Type> || (owner.Namespace = "System.Reflection"
                                                     && owner.Assembly = typeof<obj>.Assembly)) then
        Some "uses reflection"
    elif owner = typeof<AppContext> && uses [ "GetData"; "TryGetSwitch" ] method.Name then
        Some "reads application-wide settings"
    elif method.Attributes.HasFlag MethodAttributes.PinvokeImpl then
        Some "calls a native runtime helper that is not listed"
    elif owner = typeof<Unsafe> || owner = typeof<RuntimeHelpers>
         || owner = typeof<Threading.Interlocked> || owner = typeof<Threading.Volatile> then
        Some "uses a runtime intrinsic whose behavior is not known from its IL"
    elif not (isNull owner) && owner.Assembly = typeof<AsyncTaskMethodBuilder>.Assembly
         && owner.Namespace = typeof<AsyncTaskMethodBuilder>.Namespace && owner.Name.StartsWith "Async"
         && uses [ "AwaitOnCompleted"; "AwaitUnsafeOnCompleted"; "SetException"; "SetResult" ] method.Name then
        Some "the async builder may schedule a continuation"
    elif not (isNull owner) && owner.IsGenericType && owner.GetGenericTypeDefinition() = typedefof<Lazy<_>>
         && method.Name = "get_Value" then
        Some "uses lazy state and may invoke a cached factory"
    else None

let private exact (kind: Type) =
    if not (kind.IsByRef || kind.IsPointer) && (kind.IsSealed || kind.IsValueType) then Some kind else None

let private supplied (method: MethodBase) =
    [ if not method.IsStatic then Argument(exact method.DeclaringType)
      for parameter in method.GetParameters() do Argument(exact parameter.ParameterType) ]

let private knownType = function
    | Local(Some kind) | Argument(Some kind) | StaticValue kind | FreshWithCallbacks(kind, _) -> Some kind
    | Text -> Some typeof<string>
    | _ -> None

let private dispatch (method: MethodBase) receiver =
    if not method.IsVirtual || method.IsFinal || method.DeclaringType.IsSealed then Some method
    else
        match knownType receiver, method with
        | Some kind, (:? MethodInfo as wanted)
             when not kind.ContainsGenericParameters ->
            let definition (memberInfo: MethodInfo) =
                if memberInfo.IsGenericMethod then memberInfo.GetGenericMethodDefinition() else memberInfo
            let found =
                if method.DeclaringType.IsInterface then
                    let map = kind.GetInterfaceMap method.DeclaringType
                    map.InterfaceMethods
                    |> Array.tryFindIndex (fun candidate -> definition candidate = definition wanted)
                    |> Option.map (fun index -> map.TargetMethods[index])
                else
                    kind.GetMethods(BindingFlags.Instance ||| BindingFlags.Public ||| BindingFlags.NonPublic)
                    |> Array.tryFind (fun candidate ->
                        definition (candidate.GetBaseDefinition()) = definition (wanted.GetBaseDefinition()))
            found |> Option.map (fun target ->
                if target.IsGenericMethodDefinition then target.MakeGenericMethod(wanted.GetGenericArguments()) :> _
                else target :> MethodBase)
        | _ -> None

// Addresses into a fresh object's slots are local, but references read out of those slots can point anywhere.
let private slot = function
    | Local _ | FreshWithCallbacks _ -> Local None
    | Argument _ -> Argument None
    | StaticSlot field -> StaticSlot field
    | StaticValue _ | ReadOnlyAddress -> ReadOnlyAddress
    | _ -> Unknown

let private contents = function
    | Argument _ -> Argument None
    | _ -> Unknown

type private State = {
    Stack: Value list
    Locals: Map<int, Value>
    Arguments: Map<int, Value>
    Callbacks: Value list
    Tentative: bool
}

type private Visit =
    | Follow of MethodBase * Value list
    | Deferred of MethodBase * Value list
    | CheckResult of MethodBase * Value list * Type
    | Effect of string
    | Unread of string
    | Unresolved of MethodBase * string
    | TentativePath of Visit

let private callbacksIn = function
    | (Closure _ | AddressOfMethod _) as callback -> [ callback ]
    | FreshWithCallbacks(_, callbacks) -> callbacks
    | _ -> []

let private followCallback tell = function
    | Closure(method, self) ->
        let values = supplied method
        tell (Deferred(method, if method.IsStatic then values else self :: List.tail values))
    | AddressOfMethod method -> tell (Deferred(method, supplied method))
    | _ -> ()

let private observeCallbacks tell value = callbacksIn value |> List.iter (followCallback tell)

let private workDescription (method: MethodBase) =
    let owner = method.DeclaringType
    // These runtime entry points only package work. An arbitrary method returning Task might run its argument.
    owner = typeof<DotElm.Core.Work> && uses [ "Now"; "Start"; "Open" ] method.Name
    || owner = typeof<DotElm.Core.Flows> && uses [ "Now"; "Start"; "Open"; "Then"; "Else" ] method.Name
    || owner = typeof<DotElm.Core.Tasks> && uses [ "AndThen"; "OnError" ] method.Name
    || owner = typeof<DotElm.Core.Platform>
       && uses [ "Map"; "Command"; "Subscription"; "CommandOfBoth"; "SubscriptionOfBoth" ] method.Name

let private isTypeInitializer (method: MethodBase) = method.Name = ConstructorInfo.TypeConstructorName

let private initializes (kind: Type) tell =
    if not (isNull kind) && not (isNull kind.TypeInitializer) then tell (Follow(kind.TypeInitializer, []))

let private writing (whereTo: string) tell = function
    | Local _ | FreshWithCallbacks _ -> ()
    | Argument _ -> tell (Effect $"writes {whereTo} supplied by the caller")
    | StaticSlot field -> tell (Effect $"writes static field {field}")
    | _ -> tell (Unread $"does not know who owns {whereTo} it writes")

let private call (target: MethodBase) isVirtual receiver arguments tell =
    let deferResult (method: MethodBase) self =
        let values = if method.IsStatic then arguments else self :: arguments
        let values = values |> List.map (function ResultFrom _ -> Unknown | value -> value)
        tell (Follow(method, values))
        Some(method, values)
    if isVirtual && typeof<Delegate>.IsAssignableFrom target.DeclaringType then
        match receiver with
        | Closure(method, self) when method.GetParameters().Length = List.length arguments -> deferResult method self
        | _ -> tell (Unresolved(target, "calls a function value of unknown origin")); None
    else
        let selected =
            if isVirtual && not (knownWithValues target (receiver :: arguments)) then dispatch target receiver
            else Some target
        match selected with
        | Some method -> deferResult method receiver
        | None -> tell (Unresolved(target, "target depends on an object of unknown class")); None

let private popCount (code: OpCode) =
    match code.StackBehaviourPop with
    | StackBehaviour.Pop0 -> 0
    | StackBehaviour.Varpop -> invalidOp $"cannot read the stack for {code.Name}"
    | behavior -> (string behavior).Split('_').Length

let private index (instruction: Instruction) =
    let name = instruction.Code.Name
    if Char.IsAsciiDigit name[name.Length - 1] then int name[name.Length - 1] - int '0' else instruction.Token

let private fieldStep (caller: MethodBase) instruction take push package tell =
    let field = fieldAt caller instruction.Token
    match instruction.Code.Name with
    | "stfld" ->
        let value, receiver = take (), take ()
        // The allocation instruction tracks the callbacks carried by a constructor's arguments.
        match receiver with
        | Local _ when caller.IsConstructor -> ()
        | _ -> observeCallbacks tell value
        writing "an object" tell receiver
    | "ldfld" ->
        let receiver = take ()
        let owner = field.DeclaringType
        let generic = owner.GetGenericArguments()
        // F# maps with scalar keys can only use the built-in comparer; their constructor taking one is internal.
        if owner.IsGenericType && owner.GetGenericTypeDefinition() = typedefof<Map<_, _>> && scalar generic[0]
           && field.FieldType = typedefof<IComparer<_>>.MakeGenericType(generic[0]) then
            push (StructuralComparer generic[0])
        else push (contents receiver)
    | "ldflda" -> take () |> slot |> push
    | name ->
        if field.DeclaringType <> caller.DeclaringType then initializes field.DeclaringType tell
        let ownInitialization = isTypeInitializer caller && field.DeclaringType = caller.DeclaringType
        let label = $"{field.DeclaringType.Name}.{field.Name}"
        let threadLocal = field.IsDefined(typeof<ThreadStaticAttribute>, false)
        if name = "stsfld" then
            let value = take ()
            if ownInitialization && not threadLocal then package value
            else tell (Effect $"writes static field {label}")
        elif name = "ldsflda" && ownInitialization && not threadLocal then push (Local None)
        else
            let stable = if threadLocal then None else PurityStorage.stableValue field
            if threadLocal then tell (Effect $"reads thread-local static field {label}")
            elif stable.IsNone then tell (Unread $"reads static field {label}, which can hold changing state")
            match name, stable with
            | "ldsflda", _ -> push (StaticSlot label)
            | _, Some PurityStorage.AlwaysNull -> push Null
            | _, Some PurityStorage.AlwaysFalse -> push (Integer 0)
            | _, Some(PurityStorage.KnownType kind) when not ownInitialization -> push (StaticValue kind)
            | _, Some(PurityStorage.KnownDelegate method) when not ownInitialization -> push (Closure(method, Null))
            | _ -> push Unknown

let private isLazy (kind: Type) = kind.IsGenericType && kind.GetGenericTypeDefinition() = typedefof<Lazy<_>>

let private hasOpenSurface (kind: Type) =
    not (kind.IsSealed || kind.IsValueType || kind.IsByRef || kind.IsPointer)

let private callResult (method: MethodInfo) (selected: (MethodBase * Value list) option) =
    let owner = method.DeclaringType
    if owner = typeof<Globalization.CultureInfo> && method.Name = "get_InvariantCulture" then InvariantCulture
    elif owner = typeof<Text.Encoding> && method.Name = "get_UTF8" then Utf8
    elif owner = charSpan && method.Name = "get_Item" then ReadOnlyAddress
    else
        let kind = method.ReturnType
        match selected with
        | Some(target, values) when (hasOpenSurface kind || isLazy kind || typeof<Delegate>.IsAssignableFrom kind)
                                    && not (PurityEffects.isFramework target.Module.Assembly) ->
            ResultFrom(target, values)
        | _ -> Unknown

let private callStep caller instruction constrained take push rememberCallback packageCallback tell =
    let target = methodAt caller instruction.Token
    let code = instruction.Code
    let arguments = [ for _ in target.GetParameters() -> take () ] |> List.rev
    let makes = code = OpCodes.Newobj
    let receiver =
        if makes then Local(Some target.DeclaringType)
        elif target.IsStatic then Unknown
        else take ()
    if code = OpCodes.Callvirt && receiver = Null then false
    elif workDescription target then
        arguments |> List.iter packageCallback
        push Unknown
        true
    elif makes && typeof<Delegate>.IsAssignableFrom target.DeclaringType then
        match arguments with
        | [ self; AddressOfMethod method ] ->
            let callback = Closure(method, self)
            rememberCallback callback
            push callback
        | _ -> tell (Unread "makes a function value of unknown origin"); push Unknown
        true
    else
        if not makes then arguments |> List.iter (observeCallbacks tell)
        if makes && not target.DeclaringType.IsValueType then
            let finalizer = target.DeclaringType.GetMethod("Finalize", BindingFlags.Instance ||| BindingFlags.NonPublic)
            if not (isNull finalizer) && finalizer.DeclaringType <> typeof<obj> then
                tell (Follow(finalizer, [ receiver ]))
        let receiver =
            match constrained with
            | Some (kind: Type) when target.IsStatic -> Local(Some kind)
            | Some kind when kind.IsValueType ->
                match receiver with
                | Argument _ -> Argument(Some kind)
                | Local _ -> Local(Some kind)
                | StaticSlot field -> StaticSlot field
                | _ -> Unknown
            | Some _ -> Unknown
            | None -> receiver
        let selected = call target (code = OpCodes.Callvirt || constrained.IsSome) receiver arguments tell
        if makes then
            match List.collect callbacksIn arguments with
            | [] -> push receiver
            | callbacks -> push (FreshWithCallbacks(target.DeclaringType, callbacks))
        elif not target.IsConstructor then
            let method = target :?> MethodInfo
            if method.ReturnType <> typeof<Void> then push (callResult method selected)
        true

let private builtInCase (declaredType: Type) (caseType: Type) =
    // The built-in union cases hold data. Their comparison and display methods fill a visitor supplied by Elm.
    declaredType.IsGenericType && caseType.IsNested && caseType.DeclaringType.IsGenericType
    && caseType.DeclaringType.GetGenericTypeDefinition() = declaredType.GetGenericTypeDefinition()
    && ((declaredType.GetGenericTypeDefinition() = typedefof<DotElm.Core.Maybe<_>>
         && uses [ "Just"; "Nothing" ] caseType.Name)
        || (declaredType.GetGenericTypeDefinition() = typedefof<DotElm.Core.Result<_, _>>
            && uses [ "Ok"; "Err" ] caseType.Name))

let private returned (returnType: Type) value tell =
    observeCallbacks tell value
    match value with
    | Null -> ()
    | Closure _ | AddressOfMethod _ -> ()
    | ResultFrom(target, values) -> tell (CheckResult(target, values, returnType))
    | (Argument _ | Unknown) when isLazy returnType || typeof<Delegate>.IsAssignableFrom returnType ->
        tell (Unread "returns work of unknown origin")
    | _ when hasOpenSurface returnType ->
        match knownType value with
        | Some kind when builtInCase returnType kind -> ()
        | Some kind when returnType.IsAssignableFrom kind ->
            let flags = BindingFlags.Public ||| BindingFlags.Instance
            for surface in Array.append [| returnType |] (returnType.GetInterfaces()) do
                for memberInfo in surface.GetMethods flags do
                    match dispatch memberInfo value with
                    | Some target when target.DeclaringType <> typeof<obj> ->
                        tell (Deferred(target, value :: List.tail (supplied target)))
                    | None -> tell (Unresolved(memberInfo, "returns an object whose callable code is not known"))
                    | _ -> ()
        | _ -> tell (Unread "returns an object whose exact class is not known")
    | _ -> ()

let private literal trackNumber (instruction: Instruction) =
    let number value = if trackNumber then Some(Integer value) else None
    match instruction.Code.Name with
    | "ldnull" -> Some Null
    | "ldstr" -> Some Text
    | "ldc.i4.m1" -> number -1
    | "ldc.i4" -> number instruction.Token
    | "ldc.i4.s" -> number (int (sbyte instruction.Token))
    | name when name.StartsWith "ldc.i4." -> number (index instruction)
    | _ -> None

let private methodAddress caller instruction take tell =
    let target = methodAt caller instruction.Token
    if instruction.Code = OpCodes.Ldftn then AddressOfMethod target
    else
        match dispatch target (take ()) with
        | Some method -> AddressOfMethod method
        | None -> tell (Unresolved(target, "target depends on an object of unknown class")); Unknown

let private finish name result stack callbacks tell =
    callbacks |> List.iter (followCallback tell)
    match result, stack with
    | Some kind, value :: _ when name = "ret" -> returned kind value tell
    | _ -> ()

let private step caller instruction constrained cannotTrack cached trackNumber result tell (state: State) =
    let code = instruction.Code
    let mutable stack, locals, arguments = state.Stack, state.Locals, state.Arguments
    let mutable callbacks = state.Callbacks
    let remember callback = if not (List.contains callback callbacks) then callbacks <- callback :: callbacks
    let package value =
        for callback in callbacksIn value do callbacks <- List.filter ((<>) callback) callbacks
    let take () = let value = List.head stack in stack <- List.tail stack; value
    let push value = stack <- value :: stack
    let drop count = for _ in 1..count do take () |> ignore
    let name = code.Name
    let at () = index instruction
    let read slots = push (Map.tryFind (at ()) slots |> Option.defaultValue Unknown)
    let mutable returns = true
    let (|Literal|_|) _ = literal trackNumber instruction
    match name with
    | Literal value -> push value
    | "dup" -> let value = take () in push value; push value
    | "ldloca" | "ldloca.s" | "ldarga" | "ldarga.s" -> push (Local None)
    | _ when name.StartsWith "ldloc" -> if cannotTrack "ldloca" (at ()) then push Unknown else read locals
    | _ when name.StartsWith "ldarg" -> if cannotTrack "ldarga" (at ()) then push Unknown else read arguments
    | _ when name.StartsWith "stloc" -> locals <- Map.add (at ()) (take ()) locals
    | "starg" | "starg.s" -> arguments <- Map.add (at ()) (take ()) arguments
    | "newarr" -> drop 1; push (Local(Some((typeAt caller instruction.Token).MakeArrayType())))
    | "box" ->
        drop 1
        let kind = typeAt caller instruction.Token
        push (if kind.IsValueType && isNull (Nullable.GetUnderlyingType kind) then Local(Some kind) else Unknown)
    | "castclass" -> ()
    | "isinst" -> push (if take () = Null then Null else Unknown)
    | "ldsfld" when cached -> push Null
    | "stsfld" when cached -> drop 1
    | "ldflda" | "ldfld" | "stfld" | "ldsfld" | "ldsflda" | "stsfld" ->
        fieldStep caller instruction take push package tell
    | "ldelema" -> drop 1; take () |> slot |> push
    | _ when name.StartsWith "ldelem" -> drop 1; take () |> contents |> push
    | _ when name.StartsWith "ldind" || name = "ldobj" ->
        let address = take ()
        if address = Unknown then tell (Unread "reads through an address of unknown origin")
        push (contents address)
    | "localloc" -> drop 1; push Unknown; tell (Unread "uses stack storage whose initialization is unknown")
    | _ when name.StartsWith "stelem" -> take () |> observeCallbacks tell; drop 1; take () |> writing "an array" tell
    | _ when name.StartsWith "stind" || name = "stobj" || name = "cpobj" ->
        drop 1; take () |> writing "a location" tell
    | "initobj" -> take () |> writing "a location" tell
    | "initblk" | "cpblk" -> drop 2; take () |> writing "a location" tell
    | "unbox" -> take () |> slot |> push
    | "ldftn" | "ldvirtftn" -> methodAddress caller instruction take tell |> push
    | "call" | "callvirt" | "newobj" ->
        returns <- callStep caller instruction constrained take push remember package tell
    | "calli" | "jmp" -> tell (Unread $"uses an indirect jump ({name})"); stack <- []
    | "ret" | "throw" | "rethrow" | "endfinally" | "endfilter" ->
        finish name result stack callbacks tell
        stack <- []
    | "leave" | "leave.s" -> stack <- []
    | _ ->
        drop (popCount code)
        for _ in 1..(if code.StackBehaviourPush = StackBehaviour.Push0 then 0 else 1) do push Unknown
    { state with Stack = stack; Locals = locals; Arguments = arguments; Callbacks = callbacks }, returns

let private takesBranch (instruction: Instruction) stack =
    let truth =
        match stack with
        | (Null | Integer 0) :: _ -> Some false
        | (Text | Integer _ | Local _ | Closure _ | FreshWithCallbacks _) :: _ -> Some true
        | _ -> None
    match instruction.Code.Name with
    | "brtrue" | "brtrue.s" -> truth
    | "brfalse" | "brfalse.s" -> Option.map not truth
    | _ -> None

let private seedHandlers offset (instruction: Instruction) before empty send clauses =
    for (clause: ExceptionHandlingClause) in clauses do
        let catches = clause.Flags = ExceptionHandlingClauseOptions.Clause
        let filters = clause.Flags = ExceptionHandlingClauseOptions.Filter
        if offset = clause.TryOffset then
            let handler = { empty with Tentative = true; Stack = if catches || filters then [ Unknown ] else [] }
            send clause.HandlerOffset handler
            if filters then send clause.FilterOffset handler
        let inTry address = address >= clause.TryOffset && address < clause.TryOffset + clause.TryLength
        if clause.Flags = ExceptionHandlingClauseOptions.Finally && instruction.Code.Name.StartsWith "leave"
           && inTry offset && (instruction.Destinations |> List.forall (inTry >> not)) then
            send clause.HandlerOffset { empty with Tentative = before.Tentative }

let private comparisonLiteral caller (code: Instruction array) position =
    // The only integer facts the effect table needs are explicit comparison modes. Keeping every constant
    // through loop joins multiplies paths without settling more effects.
    if position + 1 >= code.Length || not (code[position].Code.Name.StartsWith "ldc.i4") then false
    else
        let next = code[position + 1]
        if next.Code <> OpCodes.Call && next.Code <> OpCodes.Callvirt then false
        else
            let target = methodAt caller next.Token
            target.DeclaringType = typeof<string>
            && (target.GetParameters() |> Array.exists (fun parameter ->
                parameter.ParameterType = typeof<StringComparison>))

let private scan method values (body: MethodBody) result tell =
    let instructions = decode (body.GetILAsByteArray()) |> List.toArray
    let indexes = instructions |> Array.mapi (fun index instruction -> instruction.Offset, index) |> dict
    let caches = PurityStorage.delegateCacheOffsets method instructions
    let addressed =
        instructions |> Array.choose (fun instruction ->
            let name = instruction.Code.Name
            if name.StartsWith "ldloca" || name.StartsWith "ldarga" then Some(name.Split('.')[0], index instruction)
            else None) |> Set.ofArray
    // A possible alias at a join is not evidence of a write to a caller's value. Keep separate witnesses.
    let states = Dictionary<int, HashSet<State>>()
    let waiting = Queue<int * State>()
    let send offset state =
        match states.TryGetValue offset with
        | true, before when before.Contains state -> ()
        | true, before when before.Count >= 32 -> tell (Unread "has too many paths reaching one instruction")
        | true, before -> before.Add state |> ignore; waiting.Enqueue(offset, state)
        | _ -> states.Add(offset, HashSet [ state ]); waiting.Enqueue(offset, state)
    let arguments = values |> List.indexed |> Map.ofList
    let reassigned =
        instructions
        |> Array.choose (fun instruction ->
            if instruction.Code.Name.StartsWith "starg" then Some(index instruction) else None)
        |> Set.ofArray
    let stable = arguments |> Map.filter (fun index _ -> not (reassigned.Contains index))
    let empty = { Stack = []; Locals = Map.empty; Arguments = stable; Callbacks = []; Tentative = false }
    send 0 { empty with Arguments = arguments }
    let clauses = body.ExceptionHandlingClauses
    let unwinds = clauses |> Seq.exists (fun clause ->
        clause.Flags = ExceptionHandlingClauseOptions.Finally || clause.Flags = ExceptionHandlingClauseOptions.Filter)
    while waiting.Count > 0 do
        let offset, before = waiting.Dequeue()
        let position = indexes[offset]
        let instruction = instructions[position]
        let constrained =
            if position > 0 && instructions[position - 1].Code = OpCodes.Constrained then
                Some(typeAt method instructions[position - 1].Token)
            else None
        let cannotTrack name index = addressed.Contains(name, index)
        seedHandlers offset instruction before empty send clauses
        let report = if before.Tentative then TentativePath >> tell else tell
        let after, returns =
            step method instruction constrained cannotTrack (Set.contains offset caches)
                (comparisonLiteral method instructions position) result report before
        if returns then
            let after =
                if unwinds && instruction.Code.Name.StartsWith "leave" then
                    { empty with Tentative = before.Tentative; Callbacks = before.Callbacks }
                else after
            let taken = takesBranch instruction before.Stack
            if taken <> Some false then
                for destination in instruction.Destinations do send destination after
            let hasNext = position + 1 < instructions.Length && taken <> Some true
            let isIndirect = instruction.Code = OpCodes.Jmp || instruction.Code = OpCodes.Calli
            match instruction.Code.FlowControl with
            | FlowControl.Branch | FlowControl.Return | FlowControl.Throw -> ()
            | _ when hasNext && not isIndirect -> send instructions[position + 1].Offset after
            | _ -> ()

let private stateMachine (method: MethodBase) tell =
    let moveNext (attribute: CustomAttributeData) contract visit =
        let kind = attribute.ConstructorArguments[0].Value :?> Type
        let mapping = kind.GetInterfaceMap contract
        for index in 0 .. mapping.InterfaceMethods.Length - 1 do
            if mapping.InterfaceMethods[index].Name = "MoveNext" then
                let target = mapping.TargetMethods[index]
                tell (visit (target :> MethodBase, [ Local(Some kind) ]))
    method.GetCustomAttributesData()
    |> Seq.exists (fun attribute ->
        if attribute.AttributeType = typeof<AsyncStateMachineAttribute> then
            tell (Unread "starts an async state machine; its scheduling is not known")
            moveNext attribute typeof<IAsyncStateMachine> Follow
            true
        else
            if attribute.AttributeType = typeof<IteratorStateMachineAttribute> then
                moveNext attribute typeof<System.Collections.IEnumerator> Deferred
            false)

let private look (method: MethodBase) values result tell bodyVisit =
    let arguments = if method.IsStatic then values else List.tail values
    match effect method arguments with
    | Some why -> tell (Effect why)
    | None when workDescription method -> ()
    | None ->
        match moduleInitializer method.Module with
        | Ok(Some start) when start <> method -> bodyVisit (Follow(start, []))
        | Error why -> bodyVisit (Unread why)
        | _ -> ()
        if not (isTypeInitializer method) then initializes method.DeclaringType bodyVisit
        if not (isNull method.DeclaringType) && (isKnownPure method || knownWithValues method values) then ()
        else
            match unread method with
            | Some why -> bodyVisit (Unread why)
            | None when stateMachine method bodyVisit -> ()
            | None ->
                match method.GetMethodBody() with
                | null -> bodyVisit (Unread "has no .NET code to read")
                | body -> scan method values body result bodyVisit

type private Evidence = { Framework: bool; Tentative: bool; Deferred: bool; Initializer: bool }

let private returnType (memberInfo: MethodBase) =
    match memberInfo with
    | :? MethodInfo as method -> Some method.ReturnType
    | _ -> None

type private Walk() =
    let waiting = Queue<MethodBase * Value list * string list * Evidence * Type option>()
    let seen = HashSet<MethodBase * Value list * Evidence * Type option>()
    let mutable accusation = None
    let mutable unknown = None

    member _.Queue = waiting
    member _.HasEffect = accusation.IsSome
    member _.Enqueue target values path evidence result =
        if seen.Add(target, values, evidence, result) then waiting.Enqueue(target, values, path, evidence, result)

    member _.Unknown path evidence priority why =
        let why = if evidence.Deferred then $"in a function that it makes: {why}" else why
        let rank = priority, List.length path
        if unknown |> Option.forall (fun (before, _, _) -> rank < before) then unknown <- Some(rank, path, why)

    member this.Tell path evidence visit =
        match visit with
        | Follow(next, values) -> this.Enqueue next values path evidence None
        | Deferred(next, values) -> this.Enqueue next values path { evidence with Deferred = true } (returnType next)
        | CheckResult(next, values, kind) -> this.Enqueue next values path evidence (Some kind)
        | TentativePath nested -> this.Tell path { evidence with Tentative = true } nested
        | Unread why -> this.Unknown path evidence 1 why
        | Unresolved(target, why) -> this.Unknown (nameOf target :: path) evidence 1 why
        | Effect why when evidence.Deferred -> this.Unknown path evidence (if evidence.Initializer then 1 else 0) why
        | Effect why when evidence.Framework -> this.Unknown path evidence 1 $"inside .NET: {why}"
        | Effect why when evidence.Tentative ->
            this.Unknown path evidence 1 $"exception path to a possible effect is not known: {why}"
        | Effect why -> if accusation.IsNone then accusation <- Some(path, why)

    member _.Answer =
        match accusation, unknown with
        | Some(path, why), _ -> Answer.NotPure(List.rev path, why)
        | None, Some(_, path, why) -> Answer.NotKnown(List.rev path, why)
        | _ -> Answer.Pure

/// The shortest path to a witnessed effect takes precedence over any uncertainty.
let inspect (method: MethodBase) =
    let walk = Walk()
    let immediate = { Framework = false; Tentative = false; Deferred = false; Initializer = false }
    let cannotRead path evidence (problem: exn) =
        walk.Unknown path evidence 1 $"could not read .NET code ({problem.GetType().Name})"
    try
        let target = if method.IsVirtual then dispatch method (Argument(exact method.DeclaringType)) else Some method
        match target with
        | Some target ->
            let values = supplied target
            let values =
                if target.IsConstructor && not target.IsStatic then Local(Some target.DeclaringType) :: List.tail values
                else values
            walk.Enqueue target values [] immediate (returnType target)
        | None -> walk.Unknown [ nameOf method ] immediate 1 "target depends on an object of unknown class"
    with
    | :? OutOfMemoryException -> reraise ()
    | problem -> cannotRead [ nameOf method ] immediate problem
    let mutable examined = 0
    while not walk.HasEffect && walk.Queue.Count > 0 && examined < 1000 do
        examined <- examined + 1
        let current, values, callers, evidence, result = walk.Queue.Dequeue()
        let path = nameOf current :: callers
        try
            let body =
                { evidence with
                    Framework = evidence.Framework || PurityEffects.isFramework current.Module.Assembly
                    Initializer = evidence.Initializer || isTypeInitializer current }
            look current values result (walk.Tell path evidence) (walk.Tell path body)
        with
        | :? OutOfMemoryException -> reraise ()
        | problem -> cannotRead path evidence problem
    if walk.Queue.Count > 0 && not walk.HasEffect then
        let next, _, callers, evidence, _ = walk.Queue.Peek()
        walk.Unknown (nameOf next :: callers) evidence 1 "calls more methods than can be read"
    walk.Answer
