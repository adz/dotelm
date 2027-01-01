/// `dotelm bind`: an Elm foreign module and the C# that implements it, written from a list of .NET methods.
module DotElm.Cli.Bind

open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open System
open System.IO
open System.Reflection
open FSharp.Reflection
open System.Text.Json

/// One function the list asks for.
type Wanted = {
    Elm: string
    Method: string
    /// It changes nothing, so Elm may call it where it evaluates it, and a proof may rely on it.
    Pure: bool
    /// The author's reason when reading IL cannot establish purity.
    PureBecause: string option
    /// Pure and never throws, so no Result is needed.
    Total: bool
    /// Its answer is never null, although the library does not say so.
    NeverNull: bool
    /// What it does to the world, in a word. Without one, `dotelm effects` says the .NET class.
    Effect: string option
    /// What it gives has to be closed, but the library does that itself.
    Borrowed: bool
}

type Request = {
    Package: string
    Module: string
    Namespace: string
    /// Elm name and .NET full name of each class that Elm passes around without looking into it.
    Types: (string * string) list
    /// The Elm names of those that can take several calls at once.
    Shared: string list
    Functions: Wanted list
}

/// How a value looks to Elm, and what it is in .NET.
type Shape =
    | Number of Type
    | Real of Type
    | Truth
    | Text
    | Object of elm: string * Type
    /// A class that has to be closed. Elm holds it by a handle that knows whether it was, and calls take turns.
    | Held of elm: string * Type * shared: bool
    | Optional of Shape
    /// An option of F#, which .NET knows apart from what may be `null`.
    | Chosen of Shape
    | Many of Shape
    /// One of an enum's names. Elm's own custom types exist only in the program, so .NET cannot be given one.
    | Name of Type
    | Pair of Shape * Shape
    /// A dictionary that a method takes. One that it gives is a collection of pairs.
    | Table of Shape * Shape
    | Empty

/// An argument from Elm, or the token that says when the process is stopped.
type Argument =
    | Given of string * Shape
    | Stopping

type Case = { Name: string; Tag: int; Fields: (PropertyInfo * Shape) list }

/// What an Axial `Flow` fails with. The cases of a union become those of a custom type in Elm, in Elm's order.
type Problem =
    | Plain of Shape
    | Cases of Type * Case list

/// The service that a `Flow` takes from its environment, if any, and its problem.
type Work = { Service: Type option; Problem: Problem }

type Call = {
    Wanted: Wanted
    Member: MethodBase
    /// The object an instance method is called on, which Elm gives first.
    Self: Shape option
    Arguments: Argument list
    Output: Shape
    Async: bool
    ValueTask: bool
    Work: Work option
}

type Bound = {
    Calls: Call list
    Refused: (Wanted * string) list
    /// The Elm names of the types that have to be closed.
    Handles: string list
}

let private text (element: JsonElement) name =
    match element.TryGetProperty(name: string) with
    | true, value when value.ValueKind = JsonValueKind.String -> Some(value.GetString())
    | _ -> None

let private flag (element: JsonElement) name =
    match element.TryGetProperty(name: string) with
    | true, value -> value.ValueKind = JsonValueKind.True
    | _ -> false

let private wanted (element: JsonElement) =
    match text element "elm", text element "method" with
    | Some elm, Some _ when (flag element "pure" || flag element "total") && (text element "effect").IsSome ->
        Error $"{elm} is listed as pure, so it has no effect"
    | Some elm, Some method ->
        Ok {
            Elm = elm
            Method = method
            Pure = flag element "pure" || flag element "total"
            PureBecause = text element "pureBecause" |> Option.filter (String.IsNullOrWhiteSpace >> not)
            Total = flag element "total"
            NeverNull = flag element "neverNull"
            Effect = text element "effect"
            Borrowed = flag element "borrowed"
        }
    | _ -> Error "each function needs \"elm\" and \"method\""

/// Reads a list such as `{ "package": "demo/files@1.0.0", "module": "Files", "namespace": "Demo.Files",
/// "types": { "Reader": "System.IO.StreamReader" }, "functions": [ { "elm": "combine", "method":
/// "System.IO.Path.Combine(System.String, System.String)", "pure": true } ] }`.
let read (json: string) : Result<Request, string> =
    try
        use document = JsonDocument.Parse json
        let root = document.RootElement
        let all name =
            match root.TryGetProperty(name: string) with
            | true, value when value.ValueKind = JsonValueKind.Array -> List.ofSeq (value.EnumerateArray())
            | _ -> []
        let types =
            match root.TryGetProperty "types" with
            | true, value when value.ValueKind = JsonValueKind.Object -> [
                for property in value.EnumerateObject() do
                    match property.Value.ValueKind with
                    | JsonValueKind.Object ->
                        let name = text property.Value "class" |> Option.defaultValue ""
                        property.Name, name, flag property.Value "shared"
                    | _ -> property.Name, property.Value.GetString(), false
              ]
            | _ -> []
        let functions = all "functions" |> List.map wanted
        match
            text root "package",
            text root "module",
            List.tryPick
                (function
                | Error e -> Some e
                | Ok _ -> None)
                functions
        with
        | _, _, Some problem -> Error problem
        | Some package, Some name, None ->
            Ok {
                Package = package
                Module = name
                Namespace = text root "namespace" |> Option.defaultValue (name.Replace(".", ""))
                Types = types |> List.map (fun (elm, dotnet, _) -> elm, dotnet)
                Shared = [
                    for elm, _, shared in types do
                        if shared then elm
                ]
                Functions =
                    functions
                    |> List.choose (function
                        | Ok one -> Some one
                        | Error _ -> None)
            }
        | _ -> Error "the list needs \"package\" and \"module\""
    with :? JsonException as problem ->
        Error $"the list is not JSON: {problem.Message}"

let private aliases =
    dict [
        "System.String", "string"
        "System.Boolean", "bool"
        "System.Int64", "long"
        "System.Int32", "int"
        "System.Int16", "short"
        "System.Byte", "byte"
        "System.SByte", "sbyte"
        "System.UInt16", "ushort"
        "System.UInt32", "uint"
        "System.UInt64", "ulong"
        "System.Double", "double"
        "System.Single", "float"
        "System.Object", "object"
    ]

/// How C# writes a type, with its namespace (and `global::`) or without.
let rec private written whole (kind: Type) =
    if kind.IsArray then
        written whole (kind.GetElementType()) + "[]"
    elif kind.IsGenericType && kind.GetGenericTypeDefinition() = typedefof<Nullable<_>> then
        written whole (kind.GetGenericArguments()[0]) + "?"
    else
        match aliases.TryGetValue(if kind.IsGenericType then "" else kind.FullName) with
        | true, alias -> alias
        | _ ->
            let definition = if kind.IsGenericType then kind.GetGenericTypeDefinition() else kind
            let name = if whole then "global::" + definition.FullName else definition.Name
            let name = name.Replace('+', '.')
            match name.IndexOf '`' with
            | -1 -> name
            | at ->
                let arguments = kind.GetGenericArguments() |> Array.map (written whole) |> String.concat ", "
                $"{name[.. at - 1]}<{arguments}>"

/// How C# writes a type, as readers know it.
let csharp kind = written true kind

/// A class as the list names it.
let private listed (kind: Type) = if kind.IsGenericType then (csharp kind).Replace("global::", "") else kind.FullName

let private numbers =
    Collections.Generic.HashSet [
        typeof<int64>
        typeof<int>
        typeof<int16>
        typeof<byte>
        typeof<sbyte>
        typeof<uint16>
        typeof<uint32>
        typeof<uint64>
    ]

/// A collection of one kind of item that is a `List` in Elm: an argument that an array can be, or an answer that can
/// be read item by item. It is read in full while the method is called.
let private collection input (kind: Type) =
    kind.IsGenericType
    && kind.GetGenericArguments().Length = 1
    && kind.GetGenericTypeDefinition() <> typedefof<Nullable<_>>
    && (let item = kind.GetGenericArguments()[0]
        if input then
            kind.IsAssignableFrom(item.MakeArrayType())
        else
            typedefof<Collections.Generic.IEnumerable<_>>.MakeGenericType(item).IsAssignableFrom kind)

let private isGeneric (definition: Type) (kind: Type) =
    kind.IsGenericType && kind.GetGenericTypeDefinition() = definition

/// Whether a dictionary's own arguments are its keys and values, and it can be made from one, or read as pairs.
let private isTable input (kind: Type) =
    kind.IsGenericType
    && kind.GetGenericArguments().Length = 2
    && (let arguments = kind.GetGenericArguments()
        if input then
            kind.IsAssignableFrom(typedefof<Collections.Generic.Dictionary<_, _>>.MakeGenericType arguments)
        else
            let entry = typedefof<Collections.Generic.KeyValuePair<_, _>>.MakeGenericType arguments
            typedefof<Collections.Generic.IEnumerable<_>>.MakeGenericType(entry).IsAssignableFrom kind)

/// What a value is in Elm. `mayBeNull` says from .NET's nullability information whether a `null` has to be a `Maybe`.
/// What gives a class its Elm type, when a list for bind has the binding.
let private nameIt = "name it under \"types\""

let rec private shapeOf (objects: Map<string, Type -> Shape>) input mayBeNull (kind: Type) (nulls: NullabilityInfo) =
    let both () =
        let part index =
            shapeOf objects input mayBeNull (kind.GetGenericArguments()[index]) nulls.GenericTypeArguments[index]
        part 0 |> Result.bind (fun key -> part 1 |> Result.map (fun value -> key, value))
    let plain =
        if objects.ContainsKey(csharp kind) then
            Ok(objects[csharp kind]kind)
        elif numbers.Contains kind then
            Ok(Number kind)
        elif kind = typeof<double> || kind = typeof<single> then
            Ok(Real kind)
        elif kind = typeof<bool> then
            Ok Truth
        elif kind = typeof<string> then
            Ok Text
        elif kind.IsEnum then
            Ok(Name kind)
        elif isGeneric typedefof<Collections.Generic.KeyValuePair<_, _>> kind then
            both () |> Result.map Pair
        elif isTable input kind then
            both () |> Result.map (if input then Table else Pair >> Many)
        elif kind.IsArray && kind.GetArrayRank() = 1 then
            shapeOf objects input mayBeNull (kind.GetElementType()) nulls.ElementType |> Result.map Many
        elif collection input kind then
            shapeOf objects input mayBeNull (kind.GetGenericArguments()[0]) nulls.GenericTypeArguments[0]
            |> Result.map Many
        else
            Error $"{listed kind} has no Elm type: {nameIt} to pass it as it is"
    match Nullable.GetUnderlyingType kind with
    | _ when isGeneric typedefof<option<_>> kind ->
        shapeOf objects input mayBeNull (kind.GetGenericArguments()[0]) nulls.GenericTypeArguments[0]
        |> Result.map Chosen
    | null when kind.IsValueType -> plain
    | null when mayBeNull nulls -> plain |> Result.map Optional
    | null -> plain
    | inner -> shapeOf objects input mayBeNull inner nulls |> Result.map Optional

let private nullability = NullabilityInfoContext()

/// An argument is a `Maybe` only where the method accepts a `null`.
let private inputOf objects (parameter: ParameterInfo) =
    if parameter.ParameterType.IsByRef || parameter.ParameterType.IsPointer then
        Error $"{parameter.Name} is passed by reference"
    else
        let accepts (nulls: NullabilityInfo) = nulls.WriteState = NullabilityState.Nullable
        shapeOf objects true accepts parameter.ParameterType (nullability.Create parameter)
        |> Result.map (fun shape -> parameter.Name, shape)

/// An answer is a `Maybe` where it may be `null`, and also where the library does not say, unless the list does.
/// In something generic .NET only says that the type it is given might allow a `null`, which the list knows better.
let private answerOf objects neverNull generic (kind: Type) (nulls: NullabilityInfo) =
    let mayBeNull (nulls: NullabilityInfo) =
        nulls.ReadState = NullabilityState.Nullable && not (neverNull && generic)
        || nulls.ReadState = NullabilityState.Unknown && not neverNull
    if kind = typeof<Void> || kind = typeof<unit> then Ok Empty else shapeOf objects false mayBeNull kind nulls

let private sameType (kind: Type) (name: string) =
    // `System.String` and `string` are one name, also inside `IEnumerable<System.String>`.
    let given = name.Trim()
    let aliased =
        aliases
        |> Seq.fold
            (fun (text: string) (pair: Collections.Generic.KeyValuePair<string, string>) ->
                Text.RegularExpressions.Regex.Replace(
                    text,
                    $@"\b{Text.RegularExpressions.Regex.Escape pair.Key}\b(?![.\w])",
                    pair.Value
                ))
            given
    let readable = csharp kind
    let forms = [ kind.FullName; kind.Name; readable; readable.Replace("global::", ""); written false kind ]
    List.contains given forms || List.contains aliased forms

/// Splits `string, Dictionary<string, int>` at the commas outside angle brackets.
let private parameterTypes (text: string) =
    let mutable depth = 0
    let parts = ResizeArray [ Text.StringBuilder() ]
    for character in text do
        match character with
        | ',' when depth = 0 -> parts.Add(Text.StringBuilder())
        | _ ->
            if character = '<' then depth <- depth + 1
            if character = '>' then depth <- depth - 1
            parts[parts.Count - 1].Append character |> ignore
    [| for part in parts -> string part |] |> Array.filter (String.IsNullOrWhiteSpace >> not)

/// `Stack<System.String>` as `Stack` and its types.
let private generic (name: string) =
    match name.IndexOf '<' with
    | -1 -> name, [||]
    | at when name.EndsWith ">" -> name[.. at - 1], parameterTypes name[at + 1 .. name.Length - 2]
    | _ -> name, [||]

let rec private findType (assemblies: Assembly list) (name: string) : Type option =
    match generic (name.Trim()) with
    | name, [||] ->
        let alias = aliases |> Seq.tryPick (fun pair -> if pair.Value = name then Some pair.Key else None)
        let name = Option.defaultValue name alias
        let named (name: string) =
            match Type.GetType name with
            | null ->
                assemblies @ List.ofArray (AppDomain.CurrentDomain.GetAssemblies())
                |> List.tryPick (fun assembly -> Option.ofObj (assembly.GetType name))
            | found -> Some found
        // F# adds this to the name of a module that has the name of a type.
        named name |> Option.orElseWith (fun () -> named (name + "Module"))
    | name, arguments ->
        match findType assemblies $"{name}`{arguments.Length}", Array.map (findType assemblies) arguments with
        | Some definition, found when Array.forall Option.isSome found ->
            try
                Some(definition.MakeGenericType(Array.choose id found))
            with :? ArgumentException ->
                None
        | _ -> None

/// A generic method with the types that the list gives it, or nothing when they do not fit.
let private given assemblies (types: string array) (found: MethodInfo) : MethodBase option =
    match types with
    | [||] -> Some found
    | _ when not found.IsGenericMethodDefinition || found.GetGenericArguments().Length <> types.Length -> None
    | _ ->
        let types = types |> Array.map (findType assemblies)
        if Array.forall Option.isSome types then
            try
                Some(found.MakeGenericMethod(Array.choose id types))
            with :? ArgumentException ->
                None
        else
            None

/// Splits `A.B<C.D>.E` before `E`, at the last dot outside angle brackets.
let private lastDot (text: string) =
    let mutable depth = 0
    let mutable found = -1
    for index in 0 .. text.Length - 1 do
        match text[index] with
        | '<' -> depth <- depth + 1
        | '>' -> depth <- depth - 1
        | '.' when depth = 0 -> found <- index
        | _ -> ()
    found

/// The class of a method, its name, and its parameter types if they are given.
let private parted (spec: string) =
    let named, parameters =
        match spec.IndexOf '(' with
        | -1 -> spec, None
        | at -> spec[.. at - 1], Some(parameterTypes (spec[at + 1 ..].TrimEnd ')'))
    if named.EndsWith "..ctor" then
        named[.. named.Length - 7], ".ctor", parameters
    else
        named[.. lastDot named - 1], named[lastDot named + 1 ..], parameters

/// The public members with this name, filtered by CLR parameters if the caller supplied them.
let private findMembers assemblies spec : Result<MethodBase list, string> =
    let typeName, name, parameters = parted spec
    let name, types = generic name
    match findType assemblies typeName with
    | None -> Error $"there is no type {typeName}"
    | Some kind ->
        let candidates: MethodBase list =
            if name = ".ctor" then
                [ for found in kind.GetConstructors() -> found ]
            else
                [
                    for found in kind.GetMethods() do
                        if found.Name = name then yield! Option.toList (given assemblies types found)
                ]
        let fits (found: MethodBase) =
            match parameters with
            | None -> true
            | Some types ->
                let given = found.GetParameters()
                given.Length = types.Length
                && Array.forall2 (fun (p: ParameterInfo) t -> sameType p.ParameterType t) given types
        match List.filter fits candidates with
        | [] ->
            let given = if parameters.IsSome then " with these parameters" else ""
            let close =
                kind.GetMembers()
                |> Array.map _.Name
                |> Array.tryFind (fun other -> String.Equals(other, name, StringComparison.OrdinalIgnoreCase))
            match close with
            | Some close when close <> name -> Error $"{typeName} has no public {name}, but {close}"
            | _ -> Error $"{typeName} has no public {name}{given}"
        | found -> Ok found

/// `System.IO.Path.Combine(System.String, System.String)`, `System.IO.StringReader..ctor(System.String)`, or a name
/// alone when it has no overloads. A generic class or method is given its types: `Enumerable.Distinct<System.String>`.
let private findMember assemblies (wanted: Wanted) : Result<MethodBase, string> =
    findMembers assemblies wanted.Method
    |> Result.bind (function
        | [ one ] -> Ok one
        | several ->
            let _, name, _ = parted wanted.Method
            let shown = several |> List.map (fun one -> one.ToString()) |> String.concat "; "
            Error $"{name} has overloads, so give its parameter types: {shown}")

let private collect results =
    match
        List.tryPick
            (function
            | Error problem -> Some problem
            | Ok _ -> None)
            results
    with
    | Some problem -> Error problem
    | None ->
        Ok(
            results
            |> List.choose (function
                | Ok value -> Some value
                | Error _ -> None)
        )

/// F# has no `null` of its own, so what it gives isn't one unless it says so.
let private isFSharp (owner: Type) = owner.Assembly.IsDefined(typeof<FSharpInterfaceDataVersionAttribute>, false)

let private isWork (found: MethodInfo) = isGeneric typedefof<Axial.Flow<_, _, _>> found.ReturnType

/// The service that work needs, when its method leaves the type of the environment open.
let private serviceOf (environment: Type) =
    if not environment.IsGenericParameter then
        Ok(if environment = typeof<unit> || environment = typeof<obj> then None else Some environment)
    else
        match environment.GetGenericParameterConstraints() with
        | [||] -> Ok None
        | [| one |] when not one.ContainsGenericParameters -> Ok(Some one)
        | several ->
            let shown = several |> Array.map listed |> String.concat ", "
            Error $"it needs several services at once ({shown}), so call it in a method of your own"

/// Work whose environment is open gets the one service that it needs.
let private withService (found: MethodBase) : Result<MethodBase, string> =
    match found with
    | :? MethodInfo as work when isWork work && work.IsGenericMethodDefinition ->
        let environment = work.ReturnType.GetGenericArguments()[0]
        match work.GetGenericArguments() with
        | [| only |] when only = environment ->
            serviceOf environment
            |> Result.map (fun service ->
                work.MakeGenericMethod(Option.defaultValue typeof<unit> service) :> MethodBase)
        | _ -> Ok found
    | _ -> Ok found

let private workOf objects (found: MethodInfo) : Result<Work option, string> =
    if not (isWork found) then
        Ok None
    else
        let types = found.ReturnType.GetGenericArguments()
        let nulls = (nullability.Create found.ReturnParameter).GenericTypeArguments[1]
        let caseOf (one: UnionCaseInfo) =
            one.GetFields()
            |> List.ofArray
            |> List.map (fun field ->
                answerOf objects true true field.PropertyType (nullability.Create field)
                |> Result.map (fun shape -> field, shape))
            |> collect
            |> Result.map (fun fields -> { Name = one.Name; Tag = one.Tag; Fields = fields })
        let problem =
            match answerOf objects true true types[1] nulls with
            | Error _ when FSharpType.IsUnion types[1] ->
                FSharpType.GetUnionCases types[1]
                |> List.ofArray
                |> List.map caseOf
                |> collect
                |> Result.map (fun cases -> Cases(types[1], cases))
            | shape -> Result.map Plain shape
        match serviceOf types[0], problem with
        | Error reason, _
        | _, Error reason -> Error reason
        | Ok service, Ok problem -> Ok(Some { Service = service; Problem = problem })

/// What an async method's task gives, or the method's own answer.
let private outcome (found: MethodInfo) =
    let kind = found.ReturnType
    let nulls = nullability.Create found.ReturnParameter
    let generic = if kind.IsGenericType then kind.GetGenericTypeDefinition() else null
    if kind = typeof<Threading.Tasks.Task> then
        typeof<Void>, nulls, true, false
    elif kind = typeof<Threading.Tasks.ValueTask> then
        typeof<Void>, nulls, true, true
    elif generic = typedefof<Threading.Tasks.Task<_>> then
        kind.GetGenericArguments()[0], nulls.GenericTypeArguments[0], true, false
    elif generic = typedefof<Threading.Tasks.ValueTask<_>> then
        kind.GetGenericArguments()[0], nulls.GenericTypeArguments[0], true, true
    elif isWork found then
        kind.GetGenericArguments()[2], nulls.GenericTypeArguments[2], false, false
    else
        kind, nulls, false, false

/// Whether a class has to be closed.
let private isClosed (kind: Type) =
    typeof<IDisposable>.IsAssignableFrom kind || typeof<IAsyncDisposable>.IsAssignableFrom kind

/// Why a method cannot be bound because of something that has to be closed.
let private closes (wanted: Wanted) self given output =
    let shapes =
        output :: Option.toList self
        @ (given
           |> List.choose (function
               | Given(_, shape) -> Some shape
               | Stopping -> None))
    let rec held inList shape =
        match shape with
        | Held(_, kind, _) -> Some(kind, inList)
        | Optional inner
        | Chosen inner -> held inList inner
        | Many inner -> held true inner
        | Pair(first, second)
        | Table(first, second) -> held true first |> Option.orElse (held true second)
        | _ -> None
    match List.choose (held false) shapes with
    | (kind, _) :: _ when wanted.Pure -> Some $"it uses a {kind.FullName}, which can be closed, so it cannot be pure"
    | found ->
        found
        |> List.tryFind snd
        |> Option.map (fun (kind, _) -> $"it has a collection of {kind.FullName}, which have to be closed one by one")

/// The object that a method is called on. A line in Elm can also call one on a text or a number.
let private selfOf isLine (objects: Map<string, Type -> Shape>) (found: MethodBase) (owner: Type) =
    if found.IsStatic || found.IsConstructor then
        Ok None
    else
        match objects.TryFind(csharp owner) with
        | Some shape -> Ok(Some(shape owner))
        | None when isLine && (owner.IsValueType || owner = typeof<string>) ->
            shapeOf objects true (fun _ -> false) owner null |> Result.map Some
        | None -> Error $"it is called on a {listed owner}, which has no Elm type: {nameIt}"

let private callOf isLine (objects: Map<string, Type -> Shape>) (wanted: Wanted) (found: MethodBase) =
    // An inherited method belongs to the class that the list names.
    let owner = found.ReflectedType
    let self = selfOf isLine objects found owner
    let arguments =
        found.GetParameters()
        |> List.ofArray
        |> List.map (fun parameter ->
            if parameter.ParameterType = typeof<Threading.CancellationToken> then
                Ok Stopping
            else
                inputOf objects parameter |> Result.map Given)
        |> collect
    let output, async, valueTask =
        match found with
        | :? MethodInfo as method ->
            let kind, nulls, async, valueTask = outcome method
            let generic = method.IsGenericMethod || owner.IsGenericType
            let neverNull = wanted.NeverNull || isLine && isFSharp owner
            answerOf objects neverNull generic kind nulls, async, valueTask
        | _ ->
            match objects.TryFind(csharp owner) with
            | Some shape -> Ok(shape owner), false, false
            | None -> Error $"it makes a {listed owner}, which has no Elm type: {nameIt}", false, false
    let work =
        match found with
        | :? MethodInfo as method when isLine -> workOf objects method
        | :? MethodInfo as method when isWork method ->
            Error "it gives an Axial Flow, which only a dotnet line in Elm can call"
        | _ -> Ok None
    match self, arguments, output with
    | _ when found.ContainsGenericParameters ->
        Error $"it is generic, so give its types, as in {found.Name}<System.String>"
    | Error problem, _, _
    | _, Error problem, _
    | _, _, Error problem -> Error problem
    | Ok self, Ok given, Ok output when (closes wanted self given output).IsSome ->
        Error (closes wanted self given output).Value
    | _ when wanted.Pure && Result.toOption work |> Option.exists Option.isSome ->
        Error "it gives work that is still to be done, so declare a Task and remove pure"
    | _ when wanted.Pure && async -> Error "it is async, so it cannot be pure"
    | _, _, Ok Empty when wanted.Pure -> Error "it is listed as pure but gives nothing, so it would do nothing"
    | _, Ok given, _ when wanted.Pure && List.contains Stopping given -> Error "it can be stopped, so it cannot be pure"
    | Ok self, Ok given, Ok output ->
        work
        |> Result.map (fun work -> {
            Wanted = wanted
            Member = found
            Self = self
            Arguments = given
            Output = output
            Async = async
            ValueTask = valueTask
            Work = work
        })

/// Whether .NET itself has every class that the list names.
let private isKnown (request: Request) =
    List.map snd request.Types
    @ (request.Functions |> List.map (fun wanted -> let owner, _, _ = parted wanted.Method in owner))
    |> List.forall (findType [] >> Option.isSome)

/// Finds every method of the list, in .NET and in these assemblies. One that cannot be bound is left out, and it says
/// why.
let bind (assemblies: Assembly list) (request: Request) : Bound =
    let handles =
        request.Types
        |> List.filter (fun (_, dotnet) -> findType assemblies dotnet |> Option.exists isClosed)
        |> List.map fst
    let objects =
        Map.ofList [
            for elm, dotnet in request.Types ->
                (findType assemblies dotnet |> Option.map csharp |> Option.defaultValue dotnet),
                fun kind ->
                    if List.contains elm handles then
                        Held(elm, kind, List.contains elm request.Shared)
                    else
                        Object(elm, kind)
        ]
    let results =
        request.Functions
        |> List.map (fun wanted -> wanted, findMember assemblies wanted |> Result.bind (callOf false objects wanted))
    {
        Calls =
            results
            |> List.choose (function
                | _, Ok call -> Some call
                | _ -> None)
        Refused =
            results
            |> List.choose (function
                | wanted, Error problem -> Some(wanted, problem)
                | _ -> None)
        Handles = handles
    }

/// The members with a name that a line in Elm can mean: methods, or a property that is read.
let private membersNamed assemblies spec =
    let typeName, name, _ = parted spec
    let isProperty =
        findType assemblies typeName
        |> Option.exists (fun kind ->
            kind.GetProperties()
            |> Array.exists (fun found -> found.Name = name && found.GetIndexParameters().Length = 0))
    match isProperty, findMembers assemblies spec with
    | false, found -> found
    // C# has no such class, and other languages can make one.
    | true, Ok _ ->
        Error $"{typeName} has a method and a property named {name}. Call the one you mean in a method of your own."
    | true, Error _ -> findMembers assemblies $"{typeName}.get_{name}"

/// A member can hide one of a class below it that takes the same.
let private withoutHidden (found: MethodBase list) =
    found
    |> List.groupBy (fun one -> one.GetParameters() |> Array.map _.ParameterType |> List.ofArray)
    |> List.map (fun (_, same) ->
        same
        |> List.reduce (fun one other -> if other.DeclaringType.IsSubclassOf one.DeclaringType then other else one))

/// What a line in Elm can mean, with the same shapes as in a list for bind. Its Elm type decides between them.
let internal candidates assemblies objects (wanted: Wanted) =
    let named =
        "say which one it is with [assembly: ElmTypeIs(\"Module.Type\", typeof(...))]" + " in the library's .NET code"
    let fitting = Result.mapError (fun (reason: string) -> reason.Replace(nameIt, named))
    membersNamed assemblies wanted.Method
    |> Result.map (withoutHidden >> List.map (withService >> Result.bind (callOf true objects wanted) >> fitting))

let rec internal elm shape : string =
    let inner shape =
        match elm shape with
        | text when text.Contains ' ' && not (text.StartsWith "( ") -> $"({text})"
        | text -> text
    match shape with
    | Number _ -> "Int"
    | Real _ -> "Float"
    | Truth -> "Bool"
    | Name _
    | Text -> "String"
    | Pair(first, second) -> $"( {elm first}, {elm second} )"
    | Table(key, value) -> elm (Many(Pair(key, value)))
    // A line in Elm knows its types with the package before them.
    | Object(name, _)
    | Held(name, _, _) -> name.Substring(name.LastIndexOf ' ' + 1)
    | Optional shape
    | Chosen shape -> "Maybe " + inner shape
    | Many shape -> "List " + inner shape
    | Empty -> "()"

let internal inputs call =
    Option.toList call.Self
    @ (call.Arguments
       |> List.choose (function
           | Given(_, shape) -> Some shape
           | Stopping -> None))

let internal signature call =
    let answer =
        let output = elm call.Output
        let output = if output.Contains ' ' && not (output.StartsWith "( ") then $"({output})" else output
        if call.Wanted.Total then
            elm call.Output
        elif call.Wanted.Pure then
            $"Result Failure {output}"
        else
            match call.Work with
            | None -> $"Task Failure {output}"
            | Some { Problem = Cases(kind, _) } -> $"Task {kind.Name} {output}"
            | Some { Problem = Plain shape } ->
                let failed = elm shape
                if failed.Contains ' ' && not (failed.StartsWith "( ") then
                    $"Task ({failed}) {output}"
                else
                    $"Task {failed} {output}"
    (inputs call |> List.map (fun shape -> let text = elm shape in if text.Contains "->" then $"({text})" else text))
    @ [ answer ]
    |> String.concat " -> "

/// The names that an enum allows, for whoever reads the module.
let private names call =
    let rec enums shape =
        match shape with
        | Name kind -> [ kind ]
        | Optional inner
        | Chosen inner
        | Many inner -> enums inner
        | Pair(first, second)
        | Table(first, second) -> enums first @ enums second
        | _ -> []
    let given =
        call.Arguments
        |> List.collect (function
            | Given(_, shape) -> enums shape
            | Stopping -> [])
    let most = 30
    (given @ enums call.Output)
    |> List.distinct
    |> List.map (fun kind ->
        let all = Enum.GetNames kind
        let shown = all |> Array.truncate most |> Array.toList |> List.chunkBySize 5
        let lines = shown |> List.map (String.concat ", ") |> String.concat ",\n"
        let rest = if all.Length > most then $"\nand {all.Length - most} more" else ""
        $"\n\nA {kind.Name} is one of these names, or for flags several with commas between:\n{lines}{rest}")
    |> String.concat ""

let private header (source: string) =
    $"Written by `dotelm bind` from {source}. Change the list and run it again instead of editing this file."

/// What gives no `Task` says that it is pure, below its signature.
let private claimOf (name: string) (reason: string option) =
    let quoted (text: string) =
        let written = text.Replace("\\", "\\\\").Replace("\"", "\\\"").Replace("\n", "\\n").Replace("\r", "\\r")
        " \"" + written + "\""
    $"{name} =\n    pure{reason |> Option.map quoted |> Option.toObj}\n"

/// The foreign module, with what was left out and why in its documentation.
let private unformatted source (request: Request) (bound: Bound) =
    let exposed =
        [ "Failure" ]
        @ (request.Types |> List.map fst)
        @ [ "failureCode"; "failureMessage"; "failureName" ]
        @ (bound.Calls |> List.map _.Wanted.Elm)
    let refused =
        match bound.Refused with
        | [] -> ""
        | refused ->
            "\n\nNot bound:\n\n"
            + (refused
               |> List.map (fun (wanted, why) -> $"  - `{wanted.Elm}`, {wanted.Method}: {why}.")
               |> String.concat "\n")
    let types = request.Types |> List.map (fun (name, dotnet) -> $"{{-| A {dotnet}. -}}\ntype {name}\n\n\n")
    let described (method: string) =
        if method.Length <= 110 then method else method.Replace("(", "(\n  ").Replace(">,", ">,\n  ")
    let functions =
        bound.Calls
        |> List.map (fun call ->
            let claim = if call.Wanted.Pure then claimOf call.Wanted.Elm call.Wanted.PureBecause else ""
            $"{{-| {described call.Wanted.Method}{names call} -}}\n{call.Wanted.Elm} : {signature call}\n{claim}")
    String.concat "" [
        $"""foreign module {request.Module} exposing
    ( {String.Join("\n    , ", exposed)}
    )

{{-| {header source}{refused}
-}}

import Task exposing (Task)


{{-| What a .NET method threw: the exception's full type name, its `HResult` and its message.
-}}
type Failure


"""
        String.concat "" types
        for name, answer in [ "failureName", "String"; "failureCode", "Int"; "failureMessage", "String" ] do
            $"{name} : Failure -> {answer}\n{claimOf name None}\n\n"
        String.concat "\n\n" functions
    ]

/// The same in the layout of `dotelm format`. Otherwise a library that is formatted would no longer be what its list
/// makes.
let elmModule source (request: Request) (bound: Bound) : Flow<Host, string, string> = flow {
    let! made = Format.formatText (unformatted source request bound) |> Flow.widenError
    match made.Problem, made.Left with
    | None, None -> return made.Text
    | Some reason, _
    | _, Some reason -> return! Error $"The module {request.Module} could not be formatted: {reason}"
}

let rec private dotnet shape : string =
    match shape with
    | Number _ -> "long"
    | Real _ -> "double"
    | Truth -> "bool"
    | Name _
    | Text -> "string"
    | Pair(first, second) -> $"ElmTuple<{dotnet first}, {dotnet second}>"
    | Table(key, value) -> dotnet (Many(Pair(key, value)))
    | Object(_, kind) -> csharp kind
    | Held(_, kind, _) -> $"Handle<{csharp kind}>"
    | Optional shape
    | Chosen shape -> $"Maybe<{dotnet shape}>"
    | Many shape -> $"ElmList<{dotnet shape}>"
    | Empty -> "Unit"

let private keywords =
    set [
        "base"
        "checked"
        "class"
        "default"
        "event"
        "fixed"
        "in"
        "lock"
        "object"
        "out"
        "params"
        "ref"
        "string"
    ]

let private local (name: string) = if keywords.Contains name then "@" + name else name

/// Elm's value as the method takes it. Narrowing is checked, so a number too big for an `int` is a failure.
let rec private toDotnet depth shape (value: string) =
    let item = $"item{depth}"
    let both first second =
        let key, value = $"key{depth}", $"value{depth}"
        $"{key} => {toDotnet (depth + 1) first key}, {value} => {toDotnet (depth + 1) second value}"
    match shape with
    | Name kind -> $"Bound.Named<{csharp kind}>({value})"
    | Pair(first, second) -> $"Bound.EntryOf({value}, {both first second})"
    | Table(first, second) -> $"Bound.DictionaryOf({value}, {both first second})"
    | Number kind when kind = typeof<int64> -> value
    | Number kind -> $"checked(({csharp kind}){value})"
    | Real kind when kind = typeof<single> -> $"(float){value}"
    | Optional(Number kind | Real kind) when kind <> typeof<int64> && kind <> typeof<double> ->
        $"checked(({csharp kind}?)Bound.OrNone({value}))"
    | Optional(Number _ | Real _ | Truth) -> $"Bound.OrNone({value})"
    | Optional(Many _ | Name _ | Pair _ | Table _ as inner) ->
        $"Bound.OrNull({value}) is {{ }} {item} ? {toDotnet (depth + 1) inner item} : null"
    | Optional(Held _) -> $"Bound.OrNull({value})?.Value"
    | Optional _ -> $"Bound.OrNull({value})"
    | Chosen inner ->
        let known =
            match inner with
            | Number _
            | Real _
            | Truth -> "OrNone"
            | _ -> "OrNull"
        $"Bound.{known}({value}) is {{ }} {item} ? new({toDotnet (depth + 1) inner item}) : null"
    | Held _ -> value + ".Value"
    | Many inner -> $"Bound.ArrayOf({value}, {item} => {toDotnet (depth + 1) inner item})"
    | Real _
    | Truth
    | Text
    | Object _
    | Empty -> value

let private sharing shared = if shared then "Sharing.Together" else "Sharing.OneAtATime"

/// The method's answer as Elm has it. A `null` that was promised away is a failure all the same.
let rec private toElm depth what shape (value: string) =
    let item = $"item{depth}"
    match shape with
    | Number kind when kind = typeof<int64> -> value
    | Number kind when kind = typeof<uint64> -> $"checked((long)({value}))"
    | Number _ -> $"(long)({value})"
    | Real kind when kind = typeof<single> -> $"(double)({value})"
    | Real _
    | Truth -> value
    | Name _ -> $"Bound.NameOf({value})"
    | Pair(first, second)
    | Table(first, second) ->
        let key, entry = $"key{depth}", $"value{depth}"
        let first = toElm (depth + 1) ("a key of " + what) first key
        let second = toElm (depth + 1) ("a value of " + what) second entry
        $"Bound.PairOf({value}, {key} => {first}, {entry} => {second})"
    | Text
    | Object _ -> $"Bound.NotNull({value}, \"{what}\")"
    | Held(_, _, shared) -> $"Bound.Borrow(Bound.NotNull({value}, \"{what}\"), {sharing shared})"
    | Many inner ->
        let each = toElm (depth + 1) ("an item of " + what) inner item
        $"Bound.ListOf(Bound.NotNull({value}, \"{what}\"), {item} => {each})"
    | Optional(Number _ | Real _ | Truth as inner) -> $"Bound.MaybeOf(({dotnet inner}?)({value}))"
    | Optional(Text | Object _) -> $"Bound.MaybeOf({value})"
    | Optional inner -> $"Bound.MaybeOf({value}, {item} => {toElm (depth + 1) what inner item})"
    // C# reads the value of an option as something that may be null.
    | Chosen(Text | Object _ as inner) -> $"Bound.MaybeOf<{dotnet inner}>({value}?.Value)"
    | Chosen inner -> toElm depth what (Optional inner) $"{value}?.Value"
    | Empty -> "default(Unit)"

/// Where each character is: how many brackets are open before it. `=>` opens nothing.
let private depths (text: string) =
    let found = Array.zeroCreate text.Length
    let mutable depth = 0
    for index in 0 .. text.Length - 1 do
        let character = text[index]
        let isArrow = character = '>' && index > 0 && text[index - 1] = '='
        if not isArrow && ")}>".Contains character then depth <- depth - 1
        found[index] <- depth
        if "({<".Contains character then depth <- depth + 1
    found

/// `f(a, b)` as `f` and its arguments, when the brackets after `f` close at the end.
let private call (text: string) =
    let depth = depths text
    match text.IndexOf '(' with
    | opened when
        opened > 0
        && text.EndsWith ")"
        && depth[opened] = 0
        && Array.forall ((<) 0) depth[opened + 1 .. text.Length - 2]
        ->
        let inside = text[opened + 1 .. text.Length - 2]
        let inner = depth[opened + 1 .. text.Length - 2]
        let cuts = [
            for index in 0 .. inside.Length - 1 do
                if inside[index] = ',' && inner[index] = 1 then index
        ]
        let bounds = (-1 :: cuts) @ [ inside.Length ] |> List.pairwise
        Some(text[.. opened - 1], [ for first, last in bounds -> inside[first + 1 .. last - 1].Trim() ])
    | _ -> None

/// `x => body` as `x` and `body`, for an arrow outside any brackets.
let private lambda (text: string) =
    let depth = depths text
    let rec find from =
        match text.IndexOf(" => ", (from: int)) with
        | -1 -> None
        | at when depth[at] = 0 -> Some(text[.. at - 1], text[at + 4 ..])
        | at -> find (at + 1)
    find 0

/// Code that is too long for its line is split as C# formatters split it: after an arrow, or one argument a line.
let rec private layout indent (text: string) =
    let pad width = String(' ', width)
    // One place is for the comma or semicolon that may follow.
    if indent + text.Length < 120 then
        text
    else
        match lambda text, call text with
        | Some(head, body), _ -> $"{head} =>\n{pad (indent + 4)}{layout (indent + 4) body}"
        | None, Some(name, [ only ]) when (lambda only).IsSome ->
            let head, body = (lambda only).Value
            $"{name}({head} =>\n{pad (indent + 4)}{layout (indent + 4) body}\n{pad indent})"
        | None, Some(name, arguments) ->
            let lines = arguments |> List.map (fun argument -> pad (indent + 4) + layout (indent + 4) argument)
            let joined = String.concat ",\n" lines
            $"{name}(\n{joined}\n{pad indent})"
        | None, None -> text

let private wrapped (body: string) = layout 8 body

let private upper (name: string) = string (Char.ToUpperInvariant name[0]) + name[1..]

/// Closing goes through the handle, which then lets no other call in.
let private isClosing call =
    match call.Self with
    | Some(Held _) -> call.Arguments.IsEmpty && (call.Member.Name = "Dispose" || call.Member.Name = "DisposeAsync")
    | _ -> false

/// The handles that a call uses, as further arguments.
let private uses call =
    let given =
        call.Arguments
        |> List.choose (function
            | Given(name, shape) -> Some(local name, shape)
            | Stopping -> None)
    (call.Self |> Option.map (fun shape -> "self", shape) |> Option.toList) @ given
    |> List.choose (function
        | name, Held _ -> Some $", {name}"
        | name, Optional(Held _) -> Some $", Bound.OrNull({name})"
        | _ -> None)
    |> String.concat ""

/// Elm gives the cases of its type first, as functions that make them, and .NET knows the type by this name.
let private madeType = "TProblem"

let private makes (case: Case) = "make" + case.Name

/// The parameters for the cases that Elm gives.
let private makers call =
    match call.Work with
    | Some { Problem = Cases(_, cases) } ->
        cases
        |> List.map (fun case ->
            let kind = List.foldBack (fun (_, shape) result -> $"Fn<{dotnet shape}, {result}>") case.Fields madeType
            $"{kind} {makes case}")
    | _ -> []

/// The problem of a `Flow` as Elm's type, and what turns one into the other.
let private problemOf (what: string) problem =
    match problem with
    | Plain shape -> dotnet shape, toElm 0 $"the problem of {what}" shape "problem"
    | Cases(kind, cases) ->
        let made (case: Case) =
            case.Fields
            |> List.map (fun (field, shape) ->
                let owner = csharp field.DeclaringType
                let value = if field.DeclaringType = kind then "problem" else $"(({owner})problem)"
                let given = toElm 0 $"{case.Name} of {what}" shape $"{value}.{field.Name}"
                $".Call({given})")
            |> String.concat ""
            |> (+) (makes case)
        let one (case: Case) = $"{case.Tag} => {made case}"
        let rest = "_ => throw new System.InvalidOperationException()"
        let all = List.map one cases @ [ rest ] |> String.concat ", "
        madeType, $"problem.Tag switch {{ {all} }}"

/// What a method returns to Elm, and the code that calls the .NET method.
let private result call (what: string) (invoke: string) (uses: string) =
    let answer = dotnet call.Output
    let task = $"Task<Failure, {answer}>"
    let opening (name: string) shared (value: string) =
        let start = if call.Async then $"async stop => await {value}" else $"Bound.OwnThread(stop => {value})"
        task, $"Bound.{name}({start}, {sharing shared}{uses})"
    match call.Output with
    | output when call.Work.IsSome ->
        let work = call.Work.Value
        let environment =
            match work.Service with
            | Some service -> $"world => world.Get<{csharp service}>()"
            | None -> "_ => null!"
        let failed, problem = problemOf what work.Problem
        let given = "answer => " + toElm 0 what output "answer"
        $"Task<{failed}, {answer}>",
        $"DotElm.Core.Flows.From({environment}, () => {invoke}, problem => {problem}, {given})"
    | _ when call.Wanted.Total -> answer, toElm 0 what call.Output invoke
    | _ when call.Wanted.Pure -> $"Result<Failure, {answer}>", $"Bound.Pure(() => {toElm 0 what call.Output invoke})"
    | Empty when isClosing call -> task, "Bound.Close(self)"
    | Held(_, _, shared) when not call.Wanted.Borrowed ->
        if call.Async then
            task, $"Bound.Open(async stop => Bound.NotNull(await {invoke}, \"{what}\"), {sharing shared}{uses})"
        else
            opening "Open" shared $"Bound.NotNull({invoke}, \"{what}\")"
    | Optional(Held(_, _, shared)) when not call.Wanted.Borrowed -> opening "OpenMaybe" shared invoke
    | Empty when call.Async ->
        let started = if call.ValueTask then $"{invoke}.AsTask()" else invoke
        task, $"Bound.Start(stop => Bound.Done({started}){uses})"
    | output when call.Async -> task, $"""Bound.Start(async stop => {toElm 0 what output ("await " + invoke)}{uses})"""
    | Empty -> task, $"Bound.Blocking(stop => Bound.Done(() => {invoke}){uses})"
    | output -> task, $"Bound.Blocking(stop => {toElm 0 what output invoke}{uses})"

let private argumentOf keepOverload (parameter: ParameterInfo) argument =
    match argument with
    | Stopping -> "stop"
    | Given(name, shape) ->
        let converted = toDotnet 0 shape (local name)
        if not keepOverload then
            converted
        else
            let nullable =
                match shape with
                | Optional _ when not parameter.ParameterType.IsValueType -> "?"
                | _ -> ""
            $"({csharp parameter.ParameterType}{nullable})({converted})"

let private method keepOverload (moduleName: string) call =
    let given =
        call.Arguments
        |> List.choose (function
            | Given(name, shape) -> Some(local name, shape)
            | Stopping -> None)
    let parameters =
        (call.Self |> Option.map (fun shape -> "self", shape) |> Option.toList) @ given
        |> List.map (fun (name, shape) -> $"{dotnet shape} {name}")
        |> List.append (makers call)
    let arguments =
        List.map2 (argumentOf keepOverload) (List.ofArray (call.Member.GetParameters())) call.Arguments
        |> String.concat ", "
    let owner = call.Member.ReflectedType
    let invoke =
        let used =
            // C# writes the method that reads a property as the property.
            if call.Member.IsSpecialName && call.Member.Name.StartsWith "get_" && call.Arguments.IsEmpty then
                call.Member.Name.Substring 4
            else
                let types =
                    if call.Member.IsGenericMethod then
                        let given = call.Member.GetGenericArguments() |> Array.map csharp |> String.concat ", "
                        $"<{given}>"
                    else
                        ""
                $"{call.Member.Name}{types}({arguments})"
        if call.Member.IsConstructor then $"new {csharp owner}({arguments})"
        elif call.Member.IsStatic then $"{csharp owner}.{used}"
        else $"""{toDotnet 0 call.Self.Value "self"}.{used}"""
    let returns, body =
        result
            call
            $"{if owner.IsGenericType then written false owner else owner.Name}.{call.Member.Name}"
            invoke
            (uses call)
    let effect =
        match call.Work with
        | _ when call.Wanted.Pure -> ""
        | Some { Service = Some service } -> $", Needs(typeof({csharp service}))"
        | _ ->
            let name = call.Wanted.Effect |> Option.defaultValue (listed owner)
            $", Effect(\"{name}\")"
    let declaration =
        let given = if (makers call).IsEmpty then "" else $"<{madeType}>"
        let start = $"    public static {returns} {upper call.Wanted.Elm}{given}("
        let line = start + String.Join(", ", parameters) + ")"
        if line.Length + 3 <= 120 then
            line
        else
            start + "\n        " + String.Join(",\n        ", parameters) + "\n    )"
    $"""    [Elm("{moduleName}.{call.Wanted.Elm}"){effect}]
{declaration} =>
        {wrapped body};
"""

/// The same wrappers in a separate assembly, without the helpers generated for a foreign module.
let internal inlineFile package (types: (string * Type) list) (modules: (string * Call list) list) =
    let literal (text: string) = "\"" + JsonEncodedText.Encode(text).ToString() + "\""
    String.concat "" [
        yield "using DotElm;\nusing DotElm.Core;\n\n"
        yield $"[assembly: ElmPackage({literal package})]\n"
        for name, kind in types do
            yield $"[assembly: ElmTypeIs({literal name}, typeof({csharp kind}))]\n"
        yield "\nnamespace DotElm.Inline;\n"
        for index, (name, calls) in List.indexed modules do
            yield $"\npublic static class Binding{index}\n{{\n"
            for call in calls do
                yield method true name call
            yield "}\n"
    ]

/// The C# that implements the foreign module, one method per function.
let csharpFile source (request: Request) (bound: Bound) =
    let name = request.Module
    let types =
        request.Types
        |> List.map (fun (elm, dotnet) ->
            let written = "global::" + dotnet.Replace('+', '.')
            let written = if List.contains elm bound.Handles then $"Handle<{written}>" else written
            $"[assembly: ElmTypeIs(\"{name}.{elm}\", typeof({written}))]\n")
    String.concat "" [
        $"// {header source}\n\nusing DotElm;\nusing DotElm.Core;\n\n"
        $"[assembly: ElmPackage(\"{request.Package}\")]\n[assembly: ElmTypeIs(\"{name}.Failure\", typeof(Failure))]\n"
        String.concat "" types
        $"\nnamespace {request.Namespace};\n\n"
        "[global::System.CodeDom.Compiler.GeneratedCode(\"dotelm bind\", \"1\")]\n"
        $"public static class {name.Replace('.', '_')}Bindings\n{{\n"
        $"    [Elm(\"{name}.failureName\")]\n    public static string FailureName(Failure failure) => failure.Name;\n\n"
        $"    [Elm(\"{name}.failureCode\")]\n    public static long FailureCode(Failure failure) => failure.Code;\n\n"
        $"    [Elm(\"{name}.failureMessage\")]\n"
        "    public static string FailureMessage(Failure failure) => failure.Message;\n"
        bound.Calls |> List.map (fun call -> "\n" + method false name call) |> String.concat ""
        "}\n"
    ]

/// Where the two files go in a library folder: the Elm module under src, the C# beside elm.json.
let files library (request: Request) =
    let elm = Path.Combine(library, "src", Path.Combine(request.Module.Split '.') + ".elm")
    let code = Path.Combine(library, request.Module.Replace('.', '_') + ".Bound.cs")
    elm, code

/// How a call can fail with a value that Elm may give it, or none when it never does.
let whyItCanThrow (call: Call) : string option =
    let narrow =
        call.Arguments
        |> List.tryPick (function
            | Given(name, (Number kind | Optional(Number kind))) when kind <> typeof<int64> ->
                Some $"{name} is an {kind.Name}, and not every Int fits in it"
            | Given(name, (Name _ | Optional(Name _))) -> Some $"{name} is one of a few names, and Elm may give another"
            | _ -> None)
    narrow |> Option.orElseWith (fun () -> Throws.find call.Member)

/// What to say of each function that the list calls total, although that cannot be shown. It stays as the list says.
let doubts (bound: Bound) = [
    for call in bound.Calls do
        if call.Wanted.Total then
            match whyItCanThrow call with
            | Some why -> call.Wanted.Elm, $"it is said never to throw, but that cannot be shown: {why}"
            | None -> ()
]

let private checkPurity (source: string) assemblies request =
    let mutable hasError = false
    for wanted in request.Functions do
        if wanted.Pure then
            let label = $"{source}: {wanted.Elm} ({wanted.Method})"
            match findMember assemblies wanted |> Result.map Purity.inspect with
            | Ok(Purity.Answer.NotPure(path, why)) ->
                hasError <- true
                let details = Purity.describe path why
                Say.asideLine $"{label}: {Purity.notPureCode}: not pure: {details}. Remove the pure (or total) claim."
            | Ok(Purity.Answer.NotKnown(path, why)) when wanted.PureBecause.IsNone ->
                hasError <- true
                let details = Purity.describe path why
                Say.asideLine $"{label}: {Purity.notKnownCode}: purity is not known: {details}."
                Say.asideLine "Remove the pure claim or explain why it holds with pureBecause."
            | Ok Purity.Answer.Pure when wanted.PureBecause.IsSome ->
                Say.asideLine $"{label}: warning: the check sees that it is pure. Remove pureBecause."
            | _ -> ()
    if hasError then
        Error "Bindings were not written because a method is not pure, or nothing shows that it is."
    else
        Ok()

/// Writes both files, or only says whether they are current. Gives the exit code.
let private make check (list: string) library (request: Request) : Flow<Host, string, int> = flow {
    let! references = if isKnown request then Flow.succeed [] else Libraries.references library
    let assemblies = references |> List.map Assembly.LoadFrom
    do! checkPurity list assemblies request
    let bound = bind assemblies request
    let source = Path.GetFileName list
    let elm, code = files library request
    let! made = elmModule source request bound
    let wanted = [ elm, made; code, csharpFile source request bound ]
    for wanted, why in bound.Refused do
        Say.asideLine $"Not bound: {wanted.Elm} ({wanted.Method}): {why}."
    for name, doubt in doubts bound do
        Say.asideLine $"{name}: {doubt}."
    let isStale (path, text) =
        flow {
            let! there = FileSystem.fileExists path
            if there then
                let! found = FileSystem.readAllText path
                return found <> text
            else
                return true
        }
        |> Flow.mapError string
    if check then
        let! stale = wanted |> Flow.traverse isStale
        let stale = List.zip wanted stale |> List.filter snd |> List.map (fst >> fst)
        for path in stale do
            Say.asideLine $"{path} is not what {source} makes: run dotelm bind {list} --library {library}"
        return if stale.IsEmpty then 0 else 1
    else
        for path, text in wanted do
            do! FileSystem.createDirectory (Path.GetDirectoryName path) |> Flow.mapError string
            do! Replacing.text path text
            Say.line $"Wrote {path}"
        return 0
}

/// `dotelm bind LIST --library DIR [--check]`: writes both files, or with --check says whether they are current.
let run (arguments: string list) : int =
    let check = List.contains "--check" arguments
    match arguments |> List.filter ((<>) "--check") with
    | [ list; "--library"; library ] ->
        flow {
            let! text = FileSystem.readAllText list |> Flow.mapError (fun problem -> 2, string problem)
            let! request = read text |> Result.mapError (fun problem -> 2, $"{list}: {problem}")
            return! make check list library request |> Flow.mapError (fun problem -> 1, problem)
        }
        |> Host.run
        |> function
            | Ok code -> code
            | Error(code, problem) ->
                Say.asideLine problem
                code
    | _ ->
        Say.asideLine "dotelm bind LIST --library DIR [--check]"
        2
