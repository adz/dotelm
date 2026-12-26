/// Turns plain methods into a .NET assembly. Equal programs give equal bytes.
module DotElm.Compiler.Generate.Emit

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Reflection.Emit
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate.Flat
open DotElm.Compiler.Generate.Library
open DotElm.Compiler.Generate.EmitMethod

type private Clr = System.Type
type private Maker = System.Reflection.ConstructorInfo

type private RecordAccessors = {
    Owner: TypeBuilder
    Self: Clr
    Arguments: Clr array
    Constructor: ConstructorBuilder
    Fields: FieldInfo array
}
type private ClosureInvocation = {
    Owner: TypeBuilder
    Types: Dictionary<Type, Clr>
    TypeArguments: Clr array
    CapturedFields: FieldInfo array
    Parameters: Parameter list
    Remaining: Parameter list
    Result: Clr
}
let private publicCore = "System.Runtime"
let private attributes = TypeAttributes.Public ||| TypeAttributes.Sealed ||| TypeAttributes.BeforeFieldInit
let private overriding = MethodAttributes.Public ||| MethodAttributes.Virtual ||| MethodAttributes.HideBySig
let private object' = typeof<obj>.GetConstructor Clr.EmptyTypes

/// Names the parts of a type that has no .NET counterpart yet.
exception Unbound of string

type internal Links = {
    Methods: Map<GlobalName, MethodInfo>
    Classes: Map<GlobalName, Clr>
    Shapes: Assembly option
    Part: bool
}

let internal unlinked = { Methods = Map.empty; Classes = Map.empty; Shapes = None; Part = false }

/// Whether a value of this type can be a program's `main`.
let runs (library: Library.Library) (name: GlobalName) =
    match Map.tryFind name library.Types with
    | Some found -> typeof<IElmProgram>.IsAssignableFrom found
    | None -> false

type private Writer
    (
        name: string,
        program: Program,
        library: Library,
        modules: Map<ModuleId, Module>,
        schemes: Map<string, Scheme>,
        uses: SortedDictionary<string, struct (Module * string * int)>,
        published: HashSet<GlobalName>,
        main: Method option,
        links: Links
    ) =
    let assembly = PersistedAssemblyBuilder(AssemblyName(name), typeof<obj>.Assembly)
    let image = assembly.DefineDynamicModule name
    let documents = Dictionary<ModuleId, System.Diagnostics.SymbolStore.ISymbolDocumentWriter>()
    let document (home: Module) =
        match documents.TryGetValue home.Id with
        | true, found -> found
        | _ ->
            let found = image.DefineDocument(home.Document, Guid.Empty)
            if home.SourceHash.Length > 0 then
                found.SetCheckSum(Guid "8829d00f-11b8-4213-878b-770e8597ac16", home.SourceHash)
            documents[home.Id] <- found
            found
    let finished = ResizeArray<TypeBuilder>()
    let names = HashSet<string>()
    let unique name =
        let mutable made = name
        let mutable count = 1
        while not (names.Add made) do
            count <- count + 1
            made <- $"{name}'{count}"
        made
    let define name flags (parent: Clr) =
        let made = image.DefineType(unique name, flags, parent)
        finished.Add made
        made
    let parametersOf (count: int) = [|
        for index in 0 .. count - 1 -> if index < 26 then string (char (int 'A' + index)) else $"A{index}"
    |]
    let noTypes = Dictionary<Type, Clr>()

    let labels = Dictionary<string, struct (Clr * MethodInfo * MethodInfo)>()
    /// The interface of every record with this label: how to read it, and how to make a copy with another value.
    let label name =
        match labels.TryGetValue name with
        | true, found -> found
        | _ when links.Shapes.IsSome ->
            let kind = links.Shapes.Value.GetType($"Has_{name}", true)
            let found = struct (kind, kind.GetMethod($"get_{name}"), kind.GetMethod($"with_{name}"))
            labels[name] <- found
            found
        | _ ->
            let made =
                define
                    $"Has_{name}"
                    (TypeAttributes.Public ||| TypeAttributes.Interface ||| TypeAttributes.Abstract)
                    null
            let parameters = made.DefineGenericParameters("A", "Self")
            let flags =
                MethodAttributes.Public
                ||| MethodAttributes.Virtual
                ||| MethodAttributes.HideBySig
                ||| MethodAttributes.NewSlot
            let get = made.DefineMethod($"get_{name}", flags, parameters[0], [||])
            let copy = made.DefineMethod($"with_{name}", flags, parameters[1], [| parameters[0] :> Clr |])
            // Every record has its own, so these never run. .NET's writer leaves methods without code out of the
            // table of source lines, and all that come after would have the lines of others.
            for method in [ get; copy ] do
                let il = method.GetILGenerator()
                il.Emit OpCodes.Ldnull
                il.Emit OpCodes.Throw
            let found = struct (made :> Clr, get :> MethodInfo, copy :> MethodInfo)
            labels[name] <- found
            found

    let orders = Dictionary<string, int array>()
    /// How many values that are made once each method has.
    let fixedValues = Dictionary<int, int>()
    let contentsOf = Dictionary<GlobalName, struct (MethodInfo * Method)>()
    let homeName (id: ModuleId) =
        let name = String.Join(".", id.Name)
        if id.Package = "app" then name else id.Package.Split('@').[0].Replace('/', '_').Replace('-', '_') + "." + name

    let homes = Dictionary<ModuleId, TypeBuilder>()
    /// The class with a module's functions, values and types.
    let home id =
        match homes.TryGetValue id with
        | true, found -> found
        | _ ->
            let made =
                define
                    (homeName id)
                    (TypeAttributes.Public
                     ||| TypeAttributes.Abstract
                     ||| TypeAttributes.Sealed
                     ||| TypeAttributes.BeforeFieldInit)
                    typeof<obj>
            homes[id] <- made
            made

    /// Writes `return a.Same(b) && ...` over fields, for a value whose class is `owner`.
    let writeSame (owner: Clr) (fields: (FieldInfo * Clr) array) (method: MethodBuilder) =
        let il = method.GetILGenerator()
        let other = il.DeclareLocal owner
        let no = il.DefineLabel()
        il.Emit OpCodes.Ldarg_1
        il.Emit(OpCodes.Isinst, owner)
        il.Emit(OpCodes.Stloc, other)
        il.Emit(OpCodes.Ldloc, other)
        il.Emit(OpCodes.Brfalse, no)
        for field, kind in fields do
            il.Emit OpCodes.Ldarg_2
            il.Emit OpCodes.Ldarg_0
            il.Emit(OpCodes.Ldfld, field)
            il.Emit(OpCodes.Ldloc, other)
            il.Emit(OpCodes.Ldfld, field)
            il.Emit(OpCodes.Call, typeof<Equality>.GetMethod("Add").MakeGenericMethod kind)
            il.Emit(OpCodes.Brfalse, no)
        il.Emit OpCodes.Ldc_I4_1
        il.Emit OpCodes.Ret
        il.MarkLabel no
        il.Emit OpCodes.Ldc_I4_0
        il.Emit OpCodes.Ret
    let sameMethod (owner: TypeBuilder) =
        owner.DefineMethod("Same", overriding, typeof<bool>, [| typeof<ElmValue>; typeof<Equality> |])
    let showMethod (owner: TypeBuilder) = owner.DefineMethod("Show", overriding, typeof<Void>, [| typeof<Display> |])
    let show (il: ILGenerator) (text: string) =
        il.Emit OpCodes.Ldarg_1
        il.Emit(OpCodes.Ldstr, text)
        il.Emit(OpCodes.Call, typeof<Display>.GetMethod "Text")
    /// Defines public fields and the constructor that sets them in order, after `first` has called the parent's.
    let writeFieldsAs
        flags
        (owner: TypeBuilder)
        (self: Clr)
        (fields: (string * Clr) list)
        (first: ILGenerator -> unit)
        =
        let made = [| for name, kind in fields -> owner.DefineField(name, kind, FieldAttributes.Public ||| flags) |]
        let on =
            made
            |> Array.map (fun field ->
                if self.IsGenericType then TypeBuilder.GetField(self, field) else field :> FieldInfo)
        let constructor =
            owner.DefineConstructor(
                MethodAttributes.Public,
                CallingConventions.HasThis,
                fields |> List.map snd |> Array.ofList
            )
        let il = constructor.GetILGenerator()
        first il
        on
        |> Array.iteri (fun index field ->
            il.Emit OpCodes.Ldarg_0
            il.Emit(OpCodes.Ldarg, int16 (index + 1))
            il.Emit(OpCodes.Stfld, field))
        il.Emit OpCodes.Ret
        constructor, made, on
    /// A static field holding one instance.
    let writeOnly (owner: TypeBuilder) (self: Clr) name (constructor: ConstructorBuilder) =
        let field =
            owner.DefineField(
                name,
                self,
                FieldAttributes.Public ||| FieldAttributes.Static ||| FieldAttributes.InitOnly
            )
        let il = owner.DefineTypeInitializer().GetILGenerator()
        il.Emit(OpCodes.Newobj, constructorOn self constructor)
        il.Emit(OpCodes.Stsfld, (if self.IsGenericType then TypeBuilder.GetField(self, field) else field))
        il.Emit OpCodes.Ret
        field
    let writeFields = writeFieldsAs FieldAttributes.InitOnly
    /// `InPlace` finds records that nobody else can see, and those are changed.
    let writeRecordFields = writeFieldsAs FieldAttributes.PrivateScope

    /// `Marks` finds the same for values of every type.
    let writeCaseFields = if program.Methods |> List.exists _.IsMarked then writeRecordFields else writeFields

    let writeRecordLabel (layout: RecordAccessors) index name =
        let struct (contract, getterMethod, copyMethod) = label name
        let contractType = contract.MakeGenericType(layout.Arguments[index], layout.Self)
        layout.Owner.AddInterfaceImplementation contractType
        let flags = overriding ||| MethodAttributes.Final ||| MethodAttributes.NewSlot
        let getter = layout.Owner.DefineMethod($"get_{name}", flags, layout.Arguments[index], [||])
        let instructions = getter.GetILGenerator()
        instructions.Emit OpCodes.Ldarg_0
        instructions.Emit(OpCodes.Ldfld, layout.Fields[index])
        instructions.Emit OpCodes.Ret
        layout.Owner.DefineMethodOverride(getter, methodOn contractType getterMethod)
        let copier = layout.Owner.DefineMethod($"with_{name}", flags, layout.Self, [| layout.Arguments[index] |])
        let instructions = copier.GetILGenerator()
        layout.Fields
        |> Array.iteri (fun other field ->
            if other = index then
                instructions.Emit OpCodes.Ldarg_1
            else
                instructions.Emit OpCodes.Ldarg_0
                instructions.Emit(OpCodes.Ldfld, field))
        instructions.Emit(OpCodes.Newobj, constructorOn layout.Self layout.Constructor)
        instructions.Emit OpCodes.Ret
        layout.Owner.DefineMethodOverride(copier, methodOn contractType copyMethod)

    let importedRecord names =
        let owner =
            links.Shapes.Value.GetType("Record" + String.Join("", names |> List.map (fun name -> "_" + name)), true)
        { Class = owner; Make = owner.GetConstructors()[0]; Fields = [| for name in names -> owner.GetField name |] }

    /// A copy of a record of which only some fields are known has the others too.
    let writeShareParts (owner: TypeBuilder) (fields: FieldInfo array) (kinds: Clr array) =
        let il = owner.DefineMethod("ShareParts", overriding, typeof<Void>, [||]).GetILGenerator()
        for field, kind in Array.zip fields kinds do
            il.Emit OpCodes.Ldarg_0
            il.Emit(OpCodes.Ldfld, field)
            il.Emit(OpCodes.Call, typeof<Marks>.GetMethod("Shared").MakeGenericMethod kind)
            il.Emit OpCodes.Pop
        il.Emit OpCodes.Ret

    let records = Dictionary<string list, RecordClass>()
    let record (names: string list) =
        match records.TryGetValue names with
        | true, found -> found
        | _ when links.Shapes.IsSome ->
            let imported = importedRecord names
            records[names] <- imported
            imported
        | _ ->
            let owner =
                define
                    ("Record" + String.Join("", names |> List.map (fun name -> "_" + name)))
                    attributes
                    typeof<ElmPart>
            let parameters =
                if names.IsEmpty then
                    [||]
                else
                    owner.DefineGenericParameters(parametersOf names.Length) |> Array.map (fun item -> item :> Clr)
            let self = at owner parameters
            let start =
                typeof<ElmPart>.GetConstructor(BindingFlags.Instance ||| BindingFlags.NonPublic, null, [||], null)
            let constructor, fields, on =
                writeRecordFields owner self (List.mapi (fun index name -> name, parameters[index]) names) (fun il ->
                    il.Emit OpCodes.Ldarg_0
                    il.Emit(OpCodes.Call, start))
            writeSame self (Array.zip on parameters) (sameMethod owner)
            writeShareParts owner on parameters
            let il = (showMethod owner).GetILGenerator()
            if names.IsEmpty then
                show il "{}"
            else
                names
                |> List.iteri (fun index name ->
                    il.Emit OpCodes.Ldarg_1
                    il.Emit(if index = 0 then OpCodes.Ldc_I4_1 else OpCodes.Ldc_I4_0)
                    il.Emit(OpCodes.Ldstr, name)
                    il.Emit OpCodes.Ldarg_0
                    il.Emit(OpCodes.Ldfld, on[index])
                    il.Emit(OpCodes.Call, typeof<Display>.GetMethod("Field").MakeGenericMethod parameters[index]))
                show il " }"
            il.Emit OpCodes.Ret
            let accessors = {
                Owner = owner
                Self = self
                Arguments = parameters
                Constructor = constructor
                Fields = on
            }
            names |> List.iteri (writeRecordLabel accessors)
            let made = {
                Class = owner
                Make = constructor
                Fields = fields |> Array.map (fun field -> field :> FieldInfo)
            }
            records[names] <- made
            made

    let classes = Dictionary<GlobalName, Clr>()
    let cases = Dictionary<struct (GlobalName * int), Case>()
    let later = Queue<unit -> unit>()

    member _.Record(names: string list) = record names
    member _.Shapes(labelNames: Set<string>, recordNames: Set<string list>) =
        for name in labelNames do
            label name |> ignore
        for names in recordNames do
            record names |> ignore
    member this.Class(name: GlobalName) : Clr =
        match classes.TryGetValue name with
        | true, found -> found
        | _ ->
            match
                (Map.tryFind name links.Classes |> Option.orElseWith (fun () -> Map.tryFind name library.Types)),
                program.Types.TryGetValue name
            with
            | Some found, _ ->
                classes[name] <- found
                found
            | None, (true, layout) -> this.DefineClass layout
            | _ -> raise (Unbound $"""the type {String.Join(".", name.Module.Name)}.{name.Name}""")

    member this.Clr (types: Dictionary<Type, Clr>) (kind: Type) : Clr =
        match kind with
        | Type.Variable _
        | Type.Record(_, Some _) ->
            match types.TryGetValue kind with
            | true, found -> found
            | _ -> invalidOp $"a type is not one of its method's: {CoreText.typeText kind}"
        | Type.Unit -> typeof<DotElm.Unit>
        | Type.Function(argument, result) ->
            typedefof<Fn<_, _>>.MakeGenericType(this.Clr types argument, this.Clr types result)
        | Type.Tuple [ a; b ] -> typedefof<ElmTuple<_, _>>.MakeGenericType(this.Clr types a, this.Clr types b)
        | Type.Tuple items ->
            typedefof<ElmTuple<_, _, _>>.MakeGenericType(items |> List.map (this.Clr types) |> Array.ofList)
        | Type.Record(fields, None) ->
            let names, kinds = fields |> Map.toList |> List.unzip
            at (record names).Class (kinds |> List.map (this.Clr types) |> Array.ofList)
        | Type.Named(name, items) ->
            match TypeText.primitive name, items with
            | Some Primitive.Int, _ -> typeof<int64>
            | Some Primitive.Float, _ -> typeof<float>
            | Some Primitive.Bool, _ -> typeof<bool>
            | Some Primitive.Char, _ -> typeof<System.Text.Rune>
            | Some Primitive.String, _ -> typeof<string>
            | Some Primitive.List, [ item ] -> typedefof<ElmList<_>>.MakeGenericType(this.Clr types item)
            | _ ->
                let found = this.Class name
                match program.Types.TryGetValue name with
                | true, layout when not (Map.containsKey name library.Types) ->
                    let given = given layout.Info.Parameters items
                    at found (layout.Keys |> List.map (substitute given >> this.Clr types) |> Array.ofList)
                | _ -> at found (items |> List.map (this.Clr types) |> Array.ofList)
        | Type.Poison _ -> invalidOp "a checked program has no unknown types"

    /// Makes a class or method generic in the given types, and says what each stands for inside it.
    member _.Generic
        (keys: Type list, define: string array -> GenericTypeParameterBuilder array)
        : Dictionary<Type, Clr> =
        if keys.IsEmpty then
            noTypes
        else
            let parameters = define (parametersOf keys.Length)
            let types = Dictionary<Type, Clr>()
            List.iteri (fun index key -> types[key] <- parameters[index] :> Clr) keys
            types
    /// Requires the labels that each open record has.
    member this.Constrain(types: Dictionary<Type, Clr>) =
        for KeyValue(key, parameter) in types do
            match key with
            | Type.Record(fields, _) ->
                (parameter :?> GenericTypeParameterBuilder).SetInterfaceConstraints [|
                    for KeyValue(name, kind) in fields do
                        let struct (has, _, _) = label name
                        has.MakeGenericType(this.Clr types kind, parameter)
                |]
            | _ -> ()

    member private this.DefineClass(layout: TypeLayout) : Clr =
        let info = layout.Info
        let contents = Map.containsKey info.Name program.Contents
        let owner =
            (home info.Name.Module)
                .DefineNestedType(
                    info.Name.Name,
                    TypeAttributes.NestedPublic ||| TypeAttributes.Abstract ||| TypeAttributes.BeforeFieldInit,
                    typeof<ElmUnion>
                )
        finished.Add owner
        classes[info.Name] <- owner
        let types = this.Generic(layout.Keys, fun names -> owner.DefineGenericParameters names)
        later.Enqueue(fun () ->
            this.Constrain types
            let self = at owner [| for key in layout.Keys -> types[key] |]
            let constructor =
                owner.DefineConstructor(MethodAttributes.Assembly, CallingConventions.HasThis, [| typeof<int> |])
            let il = constructor.GetILGenerator()
            il.Emit OpCodes.Ldarg_0
            il.Emit OpCodes.Ldarg_1
            il.Emit(
                OpCodes.Call,
                typeof<ElmUnion>
                    .GetConstructors(BindingFlags.Instance ||| BindingFlags.NonPublic ||| BindingFlags.Public)[0]
            )
            il.Emit OpCodes.Ret
            if contents then later.Enqueue(fun () -> this.WriteContents(owner, self, types, layout))
            for case, kinds in info.Cases do
                this.DefineCase(layout, owner, constructor, case, kinds))
        owner

    member private this.DefineCase
        (layout: TypeLayout, owner: TypeBuilder, constructor: ConstructorBuilder, case: Constructor, kinds: Type list)
        =
        let nested =
            owner.DefineNestedType(
                case.Name,
                TypeAttributes.NestedPublic ||| TypeAttributes.Sealed ||| TypeAttributes.BeforeFieldInit
            )
        finished.Add nested
        let types = this.Generic(layout.Keys, fun names -> nested.DefineGenericParameters names)
        this.Constrain types
        let own = [| for key in layout.Keys -> types[key] |]
        let self = at nested own
        let parent = at owner own
        nested.SetParent parent
        later.Enqueue(fun () ->
            let fields = kinds |> List.mapi (fun index kind -> $"Item{index}", this.Clr types kind)
            let make, items, on =
                writeCaseFields nested self fields (fun instructions ->
                    instructions.Emit OpCodes.Ldarg_0
                    instructions.Emit(OpCodes.Ldc_I4, case.Index)
                    instructions.Emit(OpCodes.Call, constructorOn parent constructor))
            let only = if kinds.IsEmpty then writeOnly nested self "Value" make else null
            cases[struct (layout.Info.Name, case.Index)] <- {
                Class = nested
                Make = make
                Items = items |> Array.map (fun field -> field :> FieldInfo)
                Only = only
            }
            if not (program.Contents.ContainsKey layout.Info.Name) then
                writeSame self (Array.zip on (fields |> List.map snd |> Array.ofList)) (sameMethod nested)
                let instructions = (showMethod nested).GetILGenerator()
                show instructions case.Name
                for field, (_, kind) in Seq.zip on fields do
                    instructions.Emit OpCodes.Ldarg_1
                    instructions.Emit OpCodes.Ldarg_0
                    instructions.Emit(OpCodes.Ldfld, field)
                    instructions.Emit(OpCodes.Call, typeof<Display>.GetMethod("Argument").MakeGenericMethod kind)
                instructions.Emit OpCodes.Ret
                if kinds.IsEmpty then
                    let instructions =
                        nested.DefineMethod("get_IsWordy", overriding, typeof<bool>, [||]).GetILGenerator()
                    instructions.Emit OpCodes.Ldc_I4_0
                    instructions.Emit OpCodes.Ret)

    /// A collection is equal, and shown, by what its own function lists.
    member private this.WriteContents(owner: TypeBuilder, self: Clr, types: Dictionary<Type, Clr>, layout: TypeLayout) =
        later.Enqueue(fun () ->
            let struct (lists, listing: Method) = contentsOf[layout.Info.Name]
            let kind =
                match listing.Parameters with
                | [ { Type = Type.Named(_, items) } ] -> items
                | _ -> invalidOp "a collection's function takes the collection"
            // The function names its type variables itself; the class has its own.
            let given =
                (kind, layout.Info.Parameters)
                ||> List.map2 (fun item variable ->
                    (match item with
                     | Type.Variable id -> id
                     | _ -> invalidOp "a collection's function works for any contents"),
                    Type.Variable variable.Id)
                |> Map.ofList
            let lists = methodAt lists [| for key in listing.Keys -> this.Clr types (substitute given key) |]
            let result = this.Clr types (substitute given listing.Result)
            let il = (sameMethod owner).GetILGenerator()
            il.Emit OpCodes.Ldarg_2
            il.Emit OpCodes.Ldarg_0
            il.Emit(OpCodes.Call, lists)
            il.Emit OpCodes.Ldarg_1
            il.Emit(OpCodes.Castclass, self)
            il.Emit(OpCodes.Call, lists)
            il.Emit(OpCodes.Call, typeof<Equality>.GetMethod("Add").MakeGenericMethod result)
            il.Emit OpCodes.Ret
            let il = (showMethod owner).GetILGenerator()
            il.Emit OpCodes.Ldarg_1
            il.Emit(OpCodes.Ldstr, layout.Info.Name.Name)
            il.Emit OpCodes.Ldarg_0
            il.Emit(OpCodes.Call, lists)
            il.Emit(OpCodes.Call, typeof<Display>.GetMethod("Contents").MakeGenericMethod result)
            il.Emit OpCodes.Ret)

    member private _.Drain() =
        while later.Count > 0 do
            later.Dequeue () ()

    member private this.Case(constructor: Constructor) : Case =
        this.Class constructor.Type |> ignore
        this.Drain()
        match cases.TryGetValue(struct (constructor.Type, constructor.Index)) with
        | true, found -> found
        | _ ->
            let owner = this.Class constructor.Type
            match owner.GetNestedType constructor.Name with
            | null -> raise (Unbound $"the case {constructor.Name} of {constructor.Type.Name} in {owner.Name}")
            | nested ->
                let items = [| for index in 0 .. constructor.Arity - 1 -> nested.GetField $"Item{index}" |]
                let found = {
                    Class = nested
                    Make = nested.GetConstructors()[0]
                    Items = items
                    Only = nested.GetField "Value"
                }
                if Array.contains null items || (constructor.Arity = 0 && isNull found.Only) then
                    raise (Unbound $"the arguments of {constructor.Name} in {owner.Name}")
                cases[struct (constructor.Type, constructor.Index)] <- found
                found

    /// What a method's code refers to as itself.
    member val Builders = Dictionary<int, MethodInfo>()
    /// Where a module's value is kept, and what gives it when it may not be there yet.
    member val Stored = Dictionary<int, FieldBuilder>()
    member val Accessors = Dictionary<int, MethodInfo>()
    member val Closures = Dictionary<struct (int * int), struct (Clr * ConstructorBuilder * FieldBuilder)>()
    member val Scopes = Dictionary<int, Dictionary<Type, Clr>>()

    member this.Given (types: Dictionary<Type, Clr>) (called: Method) (given: Given) : Clr array = [|
        for key in called.Keys -> this.Clr types (substitute given key)
    |]

    /// A class for a method as a function value. One with more arguments than a function class can take gives another
    /// that holds the first few.
    member private this.Closure(called: Method, level: int) : struct (Clr * ConstructorBuilder * FieldBuilder) =
        match this.Closures.TryGetValue(struct (called.Id, level)) with
        | true, found -> found
        | _ ->
            let owner =
                define
                    $"{homeName called.Home.Id}/{called.Name}"
                    (TypeAttributes.NotPublic ||| TypeAttributes.Sealed ||| TypeAttributes.BeforeFieldInit)
                    typeof<obj>
            let types = this.Generic(called.Keys, fun names -> owner.DefineGenericParameters names)
            this.Constrain types
            let own = [| for key in called.Keys -> types[key] |]
            let self = at owner own
            let clr (item: Parameter) = this.Clr types item.Type
            let held = called.Captures @ List.take (level * maximumCallArguments) called.Parameters
            let waiting = List.skip (level * maximumCallArguments) called.Parameters
            let taken, rest = List.splitAt (min maximumCallArguments waiting.Length) waiting
            let result =
                (rest, called.Result)
                ||> List.foldBack (fun item result -> Type.Function(item.Type, result))
                |> this.Clr types
            let parent =
                functionClasses[taken.Length - 1].MakeGenericType [|
                    for item in taken do
                        clr item
                    result
                |]
            owner.SetParent parent
            let start =
                functionClasses[taken.Length - 1]
                    .GetConstructors(BindingFlags.Instance ||| BindingFlags.NonPublic ||| BindingFlags.Public)[0]
            let start =
                if isRuntimeType parent then
                    parent.GetConstructors(BindingFlags.Instance ||| BindingFlags.NonPublic ||| BindingFlags.Public)[0]
                else
                    TypeBuilder.GetConstructor(parent, start)
            let make, _, on =
                writeFields owner self (held |> List.mapi (fun index item -> $"held{index}", clr item)) (fun il ->
                    il.Emit OpCodes.Ldarg_0
                    il.Emit(OpCodes.Call, start))
            let only = if held.IsEmpty then writeOnly owner self "Instance" make else null
            let made = struct (owner :> Clr, make, only)
            this.Closures[struct (called.Id, level)] <- made
            this.WriteClosureCall(
                called,
                level,
                {
                    Owner = owner
                    Types = types
                    TypeArguments = own
                    CapturedFields = on
                    Parameters = taken
                    Remaining = rest
                    Result = result
                }
            )
            made

    member private this.WriteClosureCall(called: Method, level, invocation: ClosureInvocation) =
        this.WriteClosureCall(called, level, invocation, "Call")
        if called.IsMarked && invocation.Remaining.IsEmpty then this.WriteClosureCall(called, level, invocation, "Give")

    /// `Give` is for a caller that keeps nothing of what it gives.
    member private this.WriteClosureCall(called: Method, level, invocation: ClosureInvocation, name) =
        let parameters = invocation.Parameters
        let parameterType (parameter: Parameter) = this.Clr invocation.Types parameter.Type
        let invoke =
            invocation.Owner.DefineMethod(
                (name: string),
                overriding,
                invocation.Result,
                [| for parameter in parameters -> parameterType parameter |]
            )
        if not called.Imported then
            parameters
            |> List.iteri (fun index parameter ->
                invoke.DefineParameter(index + 1, ParameterAttributes.None, parameter.Name) |> ignore)
        let instructions = invoke.GetILGenerator()
        let range = called.Home.Sites[called.Body.Site]
        if not called.Imported && range.Start.Line > 0 then sequencePoint instructions (document called.Home) range
        for field in invocation.CapturedFields do
            instructions.Emit OpCodes.Ldarg_0
            instructions.Emit(OpCodes.Ldfld, field)
        parameters
        |> List.iteri (fun index parameter ->
            instructions.Emit(OpCodes.Ldarg, int16 (index + 1))
            // Whoever calls a function value may keep what it gives.
            if called.IsMarked && name = "Call" then
                let kind = parameterType parameter
                instructions.Emit(OpCodes.Call, typeof<Marks>.GetMethod("Shared").MakeGenericMethod kind))
        if invocation.Remaining.IsEmpty then
            instructions.Emit(OpCodes.Call, methodAt this.Builders[called.Id] invocation.TypeArguments)
        else
            let struct (next, constructor, _) = this.Closure(called, level + 1)
            instructions.Emit(OpCodes.Newobj, constructorOn (at next invocation.TypeArguments) constructor)
        instructions.Emit OpCodes.Ret

    member private _.Once(item: Method, kind: Clr) =
        let number = 1 + fixedValues.GetValueOrDefault item.Id
        fixedValues[item.Id] <- number
        let flags = FieldAttributes.Assembly ||| FieldAttributes.Static
        (home item.Home.Id).DefineField($"{item.Name}.once{number}", kind, flags) :> FieldInfo

    member private this.WriteMethod(item: Method) =
        let types = this.Scopes[item.Id]
        let instructions = (this.Builders[item.Id] :?> MethodBuilder).GetILGenerator()
        let references = {
            Clr = this.Clr types
            Method = fun called given -> methodAt this.Builders[called.Id] (this.Given types called given)
            Accessors = this.Accessors
            Stored = this.Stored
            Given = this.Given types
            Closure = fun called -> this.Closure(called, 0)
            Case = this.Case
            Record = record
            Label = label
            External = fun view -> library.Functions[view], schemes[view], this.Order view
            Once = fun code -> this.Once(item, this.Clr types code.Type)
        }
        EmitMethod.Writer(item, instructions, document item.Home, references).Write()

    member private this.AccessorStorage(item: Method, own: Clr array) =
        if own.Length = 0 then
            let owner = home item.Home.Id
            owner.DefineField($"{item.Name}.state", typeof<int>, FieldAttributes.Assembly ||| FieldAttributes.Static)
            :> FieldInfo,
            this.Stored[item.Id] :> FieldInfo
        else
            let owner =
                define
                    $"{homeName item.Home.Id}/{item.Name}"
                    (TypeAttributes.NotPublic
                     ||| TypeAttributes.Abstract
                     ||| TypeAttributes.Sealed
                     ||| TypeAttributes.BeforeFieldInit)
                    typeof<obj>
            let inside = this.Generic(item.Keys, fun names -> owner.DefineGenericParameters names)
            this.Constrain inside
            let state = owner.DefineField("State", typeof<int>, FieldAttributes.Public ||| FieldAttributes.Static)
            let kept =
                owner.DefineField(
                    "Value",
                    this.Clr inside item.Result,
                    FieldAttributes.Public ||| FieldAttributes.Static
                )
            let self = owner.MakeGenericType own
            TypeBuilder.GetField(self, state), TypeBuilder.GetField(self, kept)

    /// A value that is worked out when first asked for.
    member private this.WriteAccessor(item: Method) =
        let types = this.Scopes[item.Id]
        let il = (this.Accessors[item.Id] :?> MethodBuilder).GetILGenerator()
        let own = [| for key in item.Keys -> types[key] |]
        let ready = il.DefineLabel()
        let work () = il.Emit(OpCodes.Call, methodAt this.Builders[item.Id] own)
        let state, kept = this.AccessorStorage(item, own)
        let set (value: int) =
            il.Emit(OpCodes.Ldc_I4, value)
            il.Emit OpCodes.Volatile
            il.Emit(OpCodes.Stsfld, state)
        il.Emit OpCodes.Volatile
        il.Emit(OpCodes.Ldsfld, state)
        il.Emit OpCodes.Ldc_I4_2
        il.Emit(OpCodes.Beq, ready)
        if own.Length = 0 then
            // Only `Start` gets here, on one thread, so finding the work begun means that the value needs itself.
            let begin' = il.DefineLabel()
            il.Emit(OpCodes.Ldsfld, state)
            il.Emit(OpCodes.Brfalse, begin')
            il.Emit(OpCodes.Ldstr, $"""{item.Home.Path} {String.Join(".", item.Home.Id.Name)}.{item.Owner}""")
            il.Emit(OpCodes.Ldc_I8, packed item.Home.Sites[item.Body.Site])
            il.Emit(OpCodes.Call, typeof<Faults>.GetMethod "NeedsItself")
            il.Emit OpCodes.Throw
            il.MarkLabel begin'
            set 1
        work ()
        il.Emit(OpCodes.Stsfld, kept)
        set 2
        il.MarkLabel ready
        il.Emit(OpCodes.Ldsfld, kept)
        il.Emit OpCodes.Ret

    /// Which of the signature's type variables each of the method's type parameters is. They may come in any order.
    member _.Order(view: string) : int array =
        match orders.TryGetValue view with
        | true, order -> order
        | _ ->
            let method = library.Functions[view].Method
            let scheme = schemes[view]
            let own = method.GetGenericArguments()
            let order = Array.create own.Length -1
            let rec walk kind (clr: Clr) =
                match kind with
                | Type.Variable id when clr.IsGenericMethodParameter ->
                    if order[clr.GenericParameterPosition] < 0 then
                        order[clr.GenericParameterPosition] <-
                            scheme.Variables |> List.findIndex (fun variable -> variable.Id = id)
                | Type.Function(argument, result) when clr.GenericTypeArguments.Length = 2 ->
                    walk argument clr.GenericTypeArguments[0]
                    walk result clr.GenericTypeArguments[1]
                | Type.Named(_, items)
                | Type.Tuple items when clr.GenericTypeArguments.Length = items.Length ->
                    List.iteri (fun index item -> walk item clr.GenericTypeArguments[index]) items
                | _ -> ()
            let takes = Library.arity library.Functions[view] scheme.Body
            let parameters = method.GetParameters()
            filled (Flat.arguments takes scheme.Body)
            |> List.iteri (fun index kind ->
                if index < parameters.Length then walk kind parameters[index].ParameterType)
            walk (after takes scheme.Body) method.ReturnType
            orders[view] <- order
            order

    /// Why a library's method cannot stand for a signature.
    member this.Problems(view: string) : string list =
        match Map.tryFind view library.Functions with
        | None -> [ $"No library provides {view}." ]
        | Some binding ->
            let scheme = schemes[view]
            let own = binding.Method.GetGenericArguments()
            let name = $"{binding.Method.DeclaringType.Name}.{binding.Method.Name}"
            let limited (kind: Clr) =
                kind.GenericParameterAttributes &&& GenericParameterAttributes.SpecialConstraintMask
                <> GenericParameterAttributes.None
                || kind.GetGenericParameterConstraints().Length > 0
            if own |> Array.exists limited then
                [ $"{view} takes any type, and {name} limits {(Array.find limited own).Name} with a constraint." ]
            elif own.Length <> scheme.Variables.Length then
                [ $"{view} has {scheme.Variables.Length} type variables, and {name} has {own.Length}." ]
            else
                let order = this.Order view
                // With a wrong type nothing may say which is which, and the order is as good a guess as any.
                let order = if Array.sort order = [| 0 .. own.Length - 1 |] then order else [| 0 .. own.Length - 1 |]
                let types =
                    Dictionary(
                        Seq.zip
                            (order |> Array.map (fun index -> Type.Variable (List.item index scheme.Variables).Id))
                            own
                        |> Seq.map KeyValuePair
                    )
                try
                    let takes = Library.arity binding scheme.Body
                    let wanted =
                        [ for kind in filled (Flat.arguments takes scheme.Body) -> this.Clr types kind ],
                        this.Clr types (after takes scheme.Body)
                    let parameters =
                        binding.Method.GetParameters()
                        |> Array.take binding.Filled
                        |> Array.map _.ParameterType
                        |> List.ofArray
                    if wanted = (parameters, binding.Method.ReturnType) then
                        []
                    else
                        let text (parameters: Clr list, result: Clr) =
                            $"""({String.Join(", ", parameters)}) -> {result}"""
                        [ $"{view} needs {text wanted}, and {name} is {text (parameters, binding.Method.ReturnType)}." ]
                with Unbound what -> [ $"No library provides {what}, which {view} needs." ]

    /// Why `main` cannot be run.
    member this.MainProblems() : string list =
        match main with
        | None -> []
        | Some item ->
            let runs =
                match item.Result with
                | Type.Named(name, _) when item.IsValue -> runs library name
                | _ -> false
            if runs then
                []
            else
                [
                    $"{homeName item.Home.Id}.{item.Name} is not something that runs. Give it a type that a library can run, such as a program or a task."
                ]

    /// .NET's writer names the assembly where the basic types really are, which no project refers to. This names the public one
    /// instead, which has all of them. The name has to be in the file already, so a field is called that.
    static member private ReferToPublicCore(bytes: byte array, start: int, metadata: MetadataReader) =
        let name =
            metadata.FieldDefinitions
            |> Seq.map (fun field -> metadata.GetFieldDefinition(field).Name)
            |> Seq.find (fun name -> metadata.StringComparer.Equals(name, publicCore))
        let wide heap = metadata.GetHeapSize heap > 0xffff
        let blob = if wide HeapIndex.Blob then 4 else 2
        metadata.AssemblyReferences
        |> Seq.iteri (fun index reference ->
            let reference = metadata.GetAssemblyReference reference
            if metadata.StringComparer.Equals(reference.Name, typeof<obj>.Assembly.GetName().Name) then
                let row =
                    start
                    + metadata.GetTableMetadataOffset TableIndex.AssemblyRef
                    + index * metadata.GetTableRowSize TableIndex.AssemblyRef
                // After four numbers of the version, the flags and the key comes the name.
                let place = row + 12 + blob
                let offset = MetadataTokens.GetHeapOffset name
                if wide HeapIndex.String then
                    BitConverter.TryWriteBytes(bytes.AsSpan place, offset) |> ignore
                else
                    BitConverter.TryWriteBytes(bytes.AsSpan place, uint16 offset) |> ignore
                let key =
                    start
                    + metadata.GetHeapMetadataOffset HeapIndex.Blob
                    + MetadataTokens.GetHeapOffset reference.PublicKeyOrToken
                let token = Reflection.Assembly.Load(publicCore).GetName().GetPublicKeyToken()
                // The flag said that this was the whole key. The short form is its length and then the bytes.
                Array.Clear(bytes, row + 8, 4)
                bytes[key] <- byte token.Length
                Array.Copy(token, 0, bytes, key + 1, token.Length))

    /// What .NET code outside the program uses: a method or property that starts the program first if nothing has.
    member private this.Publish(item: Method, create: ConstructorBuilder, state: FieldBuilder) =
        let home = home item.Home.Id
        let asProperty = item.IsValue && item.Keys.IsEmpty
        let flags = MethodAttributes.Static ||| MethodAttributes.HideBySig ||| MethodAttributes.Public
        let made =
            home.DefineMethod(
                (if asProperty then $"get_{item.Name}" else item.Name),
                (if asProperty then flags ||| MethodAttributes.SpecialName else flags)
            )
        let types = this.Generic(item.Keys, fun names -> made.DefineGenericParameters names)
        this.Constrain types
        let result = this.Clr types item.Result
        made.SetReturnType result
        made.SetParameters([| for argument in item.Parameters -> this.Clr types argument.Type |])
        item.Parameters
        |> List.iteri (fun index argument ->
            made.DefineParameter(index + 1, ParameterAttributes.None, argument.Name) |> ignore)
        let il = made.GetILGenerator()
        // The JIT can inline the implementation into this facade; its surviving frame still needs an Elm location.
        let range = item.Home.Sites[item.Body.Site]
        if not item.Imported && range.Start.Line > 0 then sequencePoint il (document item.Home) range
        let ready = il.DefineLabel()
        il.Emit OpCodes.Volatile
        il.Emit(OpCodes.Ldsfld, state)
        il.Emit(OpCodes.Brtrue, ready)
        il.Emit(OpCodes.Newobj, create)
        il.Emit(OpCodes.Callvirt, typeof<ElmImage>.GetMethod "Start")
        il.MarkLabel ready
        let own = [| for key in item.Keys -> types[key] |]
        (match this.Accessors.TryGetValue item.Id, this.Stored.TryGetValue item.Id with
         | (true, accessor), _ -> il.Emit(OpCodes.Call, methodAt accessor own)
         | _, (true, field) -> il.Emit(OpCodes.Ldsfld, field)
         | _ ->
             item.Parameters
             |> List.iteri (fun index parameter ->
                 il.Emit(OpCodes.Ldarg, int16 index)
                 // The caller may use it again.
                 if item.IsMarked && Marks.isMarkable parameter.Type then
                     let kind = this.Clr types parameter.Type
                     il.Emit(OpCodes.Call, typeof<Marks>.GetMethod("Shared").MakeGenericMethod kind))
             il.Emit(OpCodes.Call, methodAt this.Builders[item.Id] own))
        il.Emit OpCodes.Ret
        if asProperty then home.DefineProperty(item.Name, PropertyAttributes.None, result, null).SetGetMethod made

    member private this.DefineMethod(item: Method, owner: TypeBuilder, name, visibility) =
        let flags = MethodAttributes.Static ||| MethodAttributes.HideBySig
        let method = owner.DefineMethod(name, flags ||| visibility)
        let types = this.Generic(item.Keys, fun names -> method.DefineGenericParameters names)
        this.Constrain types
        method.SetReturnType(this.Clr types item.Result)
        let arguments = item.Captures @ item.Parameters
        method.SetParameters([| for argument in arguments -> this.Clr types argument.Type |])
        arguments
        |> List.iteri (fun index argument ->
            method.DefineParameter(index + 1, ParameterAttributes.None, argument.Name) |> ignore)
        method, types

    member private this.DeclareMethods() =
        if links.Part then
            for KeyValue(_, home) in modules do
                for info in home.Types do
                    if (TypeText.primitive info.Name).IsNone && not (library.Types.ContainsKey info.Name) then
                        this.Class info.Name |> ignore
        for item in program.Methods do
            if item.Imported then
                let method = links.Methods[{ Module = item.Home.Id; Name = item.Name }]
                this.Builders[item.Id] <- method
                if item.IsValue then this.Accessors[item.Id] <- method
        for item in program.Methods |> List.filter (fun item -> not item.Imported) do
            let isPublic =
                not links.Part
                && item.Definition.IsSome
                && published.Contains { Module = item.Home.Id; Name = item.Name }
            let visible =
                if links.Part && item.Definition.IsSome then MethodAttributes.Public else MethodAttributes.Assembly
            let own = if isPublic then $"{item.Name}.own" else item.Name
            let stored = item.Definition.IsSome && item.IsValue
            let owner = home item.Home.Id
            let define name visibility = this.DefineMethod(item, owner, name, visibility)
            let made, types = define (if stored then $"{item.Name}.make" else own) visible
            this.Builders[item.Id] <- made
            this.Scopes[item.Id] <- types
            if item.Definition.IsNone && not item.Guarded then
                made.SetImplementationFlags MethodImplAttributes.AggressiveInlining
            if stored then
                // It runs once, and a fault in it should be able to name it.
                made.SetImplementationFlags MethodImplAttributes.NoInlining
                if item.Keys.IsEmpty then
                    this.Stored[item.Id] <-
                        owner.DefineField(
                            own,
                            this.Clr types item.Result,
                            FieldAttributes.Assembly ||| FieldAttributes.Static
                        )
                if links.Part || item.Delayed || not item.Keys.IsEmpty then
                    let accessor, types = define (if item.Keys.IsEmpty then $"{item.Name}.get" else own) visible
                    this.Accessors[item.Id] <- accessor
                    this.Scopes[item.Id] <- types
        for KeyValue(kind, listed) in program.Contents do
            contentsOf[kind] <- struct (this.Builders[listed.Id], listed)

    member private this.WriteBodies() =
        // A value's accessor and its own method are each generic by themselves.
        for item in program.Methods |> List.filter (fun item -> not item.Imported) do
            match this.Accessors.TryGetValue item.Id with
            | true, _ ->
                this.WriteAccessor item
                let own =
                    if item.Keys.IsEmpty then
                        noTypes
                    else
                        Dictionary(
                            Seq.zip item.Keys (this.Builders[item.Id].GetGenericArguments()) |> Seq.map KeyValuePair
                        )
                this.Scopes[item.Id] <- own
            | _ -> ()
            this.WriteMethod item
        this.Drain()

    member private this.WriteImage() =
        let owner = define "Image" attributes typeof<ElmImage>
        let create = owner.DefineDefaultConstructor MethodAttributes.Public
        owner.DefineField(publicCore, typeof<int>, FieldAttributes.Private ||| FieldAttributes.Static) |> ignore
        let state = owner.DefineField("state", typeof<int>, FieldAttributes.Assembly ||| FieldAttributes.Static)
        for item in program.Methods do
            if
                not links.Part
                && item.Definition.IsSome
                && published.Contains { Module = item.Home.Id; Name = item.Name }
            then
                this.Publish(item, create, state)
        this.WriteStart(owner, state)
        this.WriteFill owner
        this.WriteNeeds owner
        this.WriteMain owner

    member private _.WriteStart(owner: TypeBuilder, state: FieldBuilder) =
        let il = owner.DefineMethod("Start", overriding, typeof<Void>, [||]).GetILGenerator()
        il.Emit OpCodes.Ldarg_0
        il.Emit(OpCodes.Ldsflda, state)
        il.Emit(OpCodes.Call, typeof<Host>.GetMethod "Start")
        il.Emit OpCodes.Ret

    member private this.WriteFill(owner: TypeBuilder) =
        let il = owner.DefineMethod("Fill", overriding, typeof<Void>, [||]).GetILGenerator()
        for item in (if links.Part then [] else program.Values) do
            match this.Accessors.TryGetValue item.Id with
            | true, accessor ->
                il.Emit(OpCodes.Call, accessor)
                il.Emit OpCodes.Pop
            | _ ->
                il.Emit(OpCodes.Call, this.Builders[item.Id])
                il.Emit(OpCodes.Stsfld, this.Stored[item.Id])
        il.Emit OpCodes.Ret

    member private _.WriteNeeds(owner: TypeBuilder) =
        let il = owner.DefineMethod("get_Needs", overriding, typeof<Need array>, [||]).GetILGenerator()
        let needs = [
            for KeyValue(view, struct (home: Module, owner: string, place)) in uses do
                for service in library.Functions[view].Needs ->
                    view.Substring(view.LastIndexOf ' ' + 1), service, home, owner, place
        ]
        il.Emit(OpCodes.Ldc_I4, needs.Length)
        il.Emit(OpCodes.Newarr, typeof<Need>)
        needs
        |> List.iteri (fun index (name, service, home, owner, place) ->
            il.Emit OpCodes.Dup
            il.Emit(OpCodes.Ldc_I4, index)
            il.Emit(OpCodes.Ldtoken, service)
            il.Emit(OpCodes.Call, typeof<Clr>.GetMethod "GetTypeFromHandle")
            il.Emit(OpCodes.Ldstr, name)
            il.Emit(OpCodes.Ldstr, $"{home.Path} {homeName home.Id}.{owner}")
            il.Emit(OpCodes.Ldc_I8, packed home.Sites[place])
            il.Emit(OpCodes.Newobj, typeof<Need>.GetConstructors()[0])
            il.Emit(OpCodes.Stelem, typeof<Need>))
        il.Emit OpCodes.Ret

    member private this.WriteMain(owner: TypeBuilder) =
        let il = owner.DefineMethod("get_Main", overriding, typeof<obj>, [||]).GetILGenerator()
        (match main with
         | None -> il.Emit OpCodes.Ldnull
         | Some item ->
             // A type that nothing decides, such as the error of a task that cannot fail, can be anything.
             let constraints =
                 match item.Definition with
                 | Some definition ->
                     definition.Quantified |> List.map (fun item -> item.Id, item.Constraint) |> Map.ofList
                 | None -> Map.empty
             let given =
                 item.Keys
                 |> List.map (fun key ->
                     match key with
                     | Type.Variable id ->
                         match Map.tryFind id constraints with
                         | Some(Constraint.Number | Constraint.Comparable) -> typeof<int64>
                         | Some(Constraint.Appendable | Constraint.CompAppend) -> typeof<string>
                         | _ -> typeof<DotElm.Unit>
                     | _ -> typeof<DotElm.Unit>)
                 |> Array.ofList
             let types = Dictionary<Type, Clr>()
             List.iteri (fun index key -> types[key] <- given[index]) item.Keys
             let result = this.Clr types item.Result
             match this.Accessors.TryGetValue item.Id with
             | true, accessor -> il.Emit(OpCodes.Call, methodAt accessor given)
             | _ -> il.Emit(OpCodes.Ldsfld, this.Stored[item.Id])
             if result.IsValueType then il.Emit(OpCodes.Box, result))
        il.Emit OpCodes.Ret

    member private _.FinishTypes() =
        for item in finished do
            if item.IsInterface then item.CreateType() |> ignore
        for item in finished do
            if not item.IsInterface then item.CreateType() |> ignore

    member private _.Serialize() =
        use stream = new MemoryStream()
        let mutable il = Unchecked.defaultof<BlobBuilder>
        let mutable fields = Unchecked.defaultof<BlobBuilder>
        let mutable symbols = Unchecked.defaultof<MetadataBuilder>
        let metadata = assembly.GenerateMetadata(&il, &fields, &symbols)
        let contentId (blobs: IEnumerable<Blob>) =
            use hash = Security.Cryptography.IncrementalHash.CreateHash(Security.Cryptography.HashAlgorithmName.SHA256)
            for blob in blobs do
                hash.AppendData(blob.GetBytes())
            BlobContentId.FromHash(hash.GetHashAndReset())
        let pdb = PortablePdbBuilder(symbols, metadata.GetRowCounts(), MethodDefinitionHandle(), contentId)
        let portable = BlobBuilder()
        let id = pdb.Serialize portable
        let debug = PortableExecutable.DebugDirectoryBuilder()
        debug.AddCodeViewEntry(name + ".pdb", id, 0x0100us)
        debug.AddEmbeddedPortablePdbEntry(portable, 0x0100us)
        debug.AddReproducibleEntry()
        let pe =
            PortableExecutable.ManagedPEBuilder(
                PortableExecutable.PEHeaderBuilder(
                    imageCharacteristics =
                        (PortableExecutable.Characteristics.ExecutableImage ||| PortableExecutable.Characteristics.Dll)
                ),
                MetadataRootBuilder(metadata),
                il,
                mappedFieldData = fields,
                debugDirectoryBuilder = debug,
                deterministicIdProvider = contentId
            )
        let serialized = BlobBuilder()
        pe.Serialize serialized |> ignore
        serialized.WriteContentTo stream
        Writer.NormalizeImage(stream.ToArray())

    static member private NormalizeImage(bytes: byte array) =
        // .NET gives every assembly a new random identity and the time. These come from the contents instead.
        use reader = new PortableExecutable.PEReader(new MemoryStream(bytes))
        let metadata = reader.GetMetadataReader()
        let heap = metadata.GetHeapMetadataOffset HeapIndex.Guid
        let entry = MetadataTokens.GetHeapOffset(metadata.GetModuleDefinition().Mvid)
        let identity = reader.PEHeaders.MetadataStartOffset + heap + (entry - 1) * 16
        Writer.ReferToPublicCore(bytes, reader.PEHeaders.MetadataStartOffset, metadata)
        Array.Clear(bytes, identity, 16)
        Array.Clear(bytes, reader.PEHeaders.CoffHeaderStartOffset + 4, 4)
        Array.Copy(Security.Cryptography.SHA256.HashData bytes, 0, bytes, identity, 16)
        bytes

    member this.Run() : byte array =
        this.DeclareMethods()
        this.WriteBodies()
        this.WriteImage()
        this.FinishTypes()
        this.Serialize()

/// What the roots and `main` reach: the program, and each .NET function in it with one place that uses it.
let internal reach isFinished library contents modules (roots: GlobalName list) (main: GlobalName option) =
    let modules =
        Timing.step "shorter loops and calls" (fun () ->
            Joining.run library modules |> Shortcuts.run library |> Inlining.run)
    let schemes =
        Map.ofList [
            for KeyValue(_, item) in modules do
                for KeyValue(view, scheme) in item.Externals -> view, scheme
        ]
    let arity view =
        match Map.tryFind view library.Functions with
        | Some found -> Library.arity found schemes[view].Body
        | None -> Arrows.split schemes[view].Body |> fst |> List.length
    let entries = roots @ Option.toList main
    let isEntry =
        let names = HashSet<GlobalName> entries
        fun (method: Method) -> method.Definition |> Option.exists (fun definition -> names.Contains definition.Name)
    let program = Timing.step "one method for each function" (fun () -> Flat.build modules contents arity entries)
    let program =
        if isFinished then
            let special = Timing.step "versions for the types in use" (fun () -> Specialised.run program)
            let bare =
                Timing.step "types without a wrapper" (fun () ->
                    Unwrapped.run library.Types.ContainsKey isEntry special)
            let needed = Timing.step "only what is needed" (fun () -> Needed.run isEntry bare)
            Timing.step "changes in place" (fun () -> Marks.run needed)
        else
            Timing.step "changes in place" (fun () -> InPlace.run program)
    let used = SortedDictionary<string, struct (Module * string * int)>(StringComparer.Ordinal)
    for item in program.Methods do
        item.Body
        |> Flat.iterate (fun code ->
            match code.Op with
            | Op.External(view, _, _) -> used.TryAdd(view, struct (item.Home, item.Owner, code.Site)) |> ignore
            | _ -> ())
    modules, schemes, program, used

/// Something of the world outside that a program can get to: an effect that a .NET function is marked with, or a
/// service that it needs. `Owner` is a definition that uses the function, and `Range` is where.
type Effect = { Name: string; IsService: bool; Function: string; Path: string; Owner: string; Range: SourceRange }

/// The effects in reach of the roots and `main`, whether or not a run gets that far.
let effects library contents modules roots main : Effect list =
    Deep.run (fun () ->
        let _, _, _, used = reach true library contents modules roots main
        [
            for KeyValue(view, struct (home, owner, site)) in used do
                match Map.tryFind view library.Functions with
                | None -> ()
                | Some found ->
                    let named isService name = {
                        Name = name
                        IsService = isService
                        Function = view.Substring(view.LastIndexOf ' ' + 1)
                        Path = home.Path
                        Owner = String.Join(".", home.Id.Name) + "." + owner
                        Range = home.Sites[site]
                    }
                    yield! found.Effects |> List.map (named false)
                    yield! found.Needs |> List.map (fun service -> named true service.Name)
        ]
        |> List.sortBy (fun effect -> effect.IsService, effect.Name, effect.Function))

/// An assembly with what the roots and `main` reach, or what the libraries do not provide. .NET code can use the roots.
let private assemble
    isFinished
    valueMain
    (name: string)
    (library: Library)
    (contents: Map<GlobalName, GlobalName>)
    (modules: Map<ModuleId, Module>)
    (roots: GlobalName list)
    (main: GlobalName option)
    : Result<byte array, string list> =
    Deep.run (fun () ->
        let modules, schemes, program, used = reach isFinished library contents modules roots main
        let main =
            main
            |> Option.map (fun name ->
                program.Methods
                |> Seq.find (fun item ->
                    item.Home.Id = name.Module && item.Name = name.Name && item.Definition.IsSome))
        let writer = Writer(name, program, library, modules, schemes, used, HashSet<GlobalName>(roots), main, unlinked)
        match
            [
                for view in used.Keys do
                    yield! writer.Problems view
            ]
            @ (if valueMain then [] else writer.MainProblems())
        with
        | [] ->
            (try
                Ok(Timing.step "writing .NET code" writer.Run)
             with Unbound what ->
                 Error [ $"No library provides {what}." ])
        | problems -> Error problems)

/// A program entry whose value implements the host's statically known calling convention.
let value name library contents modules root = assemble false true name library contents modules [] (Some root)

/// An assembly with callable exports and an optional runnable program entry. All that is written runs, needed or not,
/// so that tests and checks find every crash.
let run name library contents modules roots main = assemble false false name library contents modules roots main

/// The same without work that nobody needs.
let finished name library contents modules roots main = assemble true false name library contents modules roots main

let internal linked
    name
    library
    contents
    modules
    (schemes: Map<string, Scheme>)
    imports
    layouts
    roots
    (published: GlobalName list)
    main
    links
    (uses: Map<string, struct (Module * string * int)>)
    (valueMain: bool)
    =
    Deep.run (fun () ->
        let arity view =
            match Map.tryFind view library.Functions with
            | Some found -> Library.arity found schemes[view].Body
            | None -> Arrows.split schemes[view].Body |> fst |> List.length
        let program =
            Flat.linked { Methods = imports; Types = layouts } modules contents arity (roots @ Option.toList main)
            |> InPlace.run
        let used = SortedDictionary<string, struct (Module * string * int)>(StringComparer.Ordinal)
        for KeyValue(view, place) in uses do
            used[view] <- place
        for item in program.Methods do
            if not item.Imported then
                item.Body
                |> Flat.iterate (fun code ->
                    match code.Op with
                    | Op.External(view, _, _) ->
                        used.TryAdd(view, struct (item.Home, item.Owner, code.Site)) |> ignore
                    | _ -> ())
        let main =
            main
            |> Option.map (fun name ->
                program.Methods
                |> List.find (fun item ->
                    item.Home.Id = name.Module && item.Name = name.Name && item.Definition.IsSome))
        let writer =
            Writer(name, program, library, modules, schemes, used, HashSet<GlobalName>(published), main, links)
        // A value main is for running one expression and showing its result, not for a program the host runs.
        match
            [
                for view in used.Keys do
                    yield! writer.Problems view
            ]
            @ (if valueMain then [] else writer.MainProblems())
        with
        | [] ->
            (try
                Ok(writer.Run(), program)
             with Unbound what ->
                 Error [ $"No library provides {what}." ])
        | problems -> Error problems)

let internal shapes name library labels records =
    Deep.run (fun () ->
        let program = { Methods = []; Values = []; Types = Dictionary(); Contents = Map.empty }
        let writer =
            Writer(
                name,
                program,
                library,
                Map.empty,
                Map.empty,
                SortedDictionary(StringComparer.Ordinal),
                HashSet(),
                None,
                unlinked
            )
        writer.Shapes(labels, records)
        writer.Run())
