/// Makes a version of a function that takes any record with certain fields, for each record that a finished program
/// gives it. A function without an annotation often is one.
///
/// .NET finds each field of such a record through an interface, and can only copy the record to change it. With the
/// type written in, neither is needed. Other generic functions stay as they are: with versions of those too, one
/// example was 3.5% larger, and none of the programs in `docs/running-speed.md` was faster (26 December 2026).
module internal DotElm.Compiler.Generate.Specialised

open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate.Flat

/// A function that calls itself with ever larger types would have versions without end.
let private mostVersions = 40

let rec private isClosed kind =
    match kind with
    | Type.Variable _
    | Type.Record(_, Some _) -> false
    | Type.Record(fields, None) -> fields |> Map.forall (fun _ kind -> isClosed kind)
    | Type.Named(_, items)
    | Type.Tuple items -> List.forall isClosed items
    | Type.Function(argument, result) -> isClosed argument && isClosed result
    | Type.Unit
    | Type.Poison _ -> true

/// The methods that take any record with certain fields, and the generic ones that lead to them: only a version of the
/// caller knows which record it is.
let private takingAnyRecord (methods: Method list) =
    let found = HashSet<int>()
    let isOpen kind =
        match kind with
        | Type.Record(_, Some _) -> true
        // every other form: it is one type variable.
        | _ -> false
    for method in methods do
        if List.exists isOpen method.Keys then found.Add method.Id |> ignore
    let leads (method: Method) =
        let mutable isSo = false
        method.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Call(called, _, _)
            | Op.Closure(called, _) -> if found.Contains called.Id then isSo <- true
            // every other form: it refers to no method that gets a version.
            | _ -> ())
        isSo
    let generic = methods |> List.filter (fun method -> not method.Keys.IsEmpty)
    let mutable count = -1
    while count < found.Count do
        count <- found.Count
        for method in generic do
            if not (found.Contains method.Id) && leads method then found.Add method.Id |> ignore
    found

let private typedParameter known (parameter: Parameter) = { parameter with Type = substitute known parameter.Type }

let rec private typedPlace known place =
    match place with
    | Place.Subject -> place
    | Place.Part(whole, step, kind) -> Place.Part(typedPlace known whole, step, substitute known kind)

let rec private typedTree known tree =
    match tree with
    | Tree.Leaf(branch, places) -> Tree.Leaf(branch, List.map (typedPlace known) places)
    | Tree.Switch(place, cases, otherwise) ->
        let cases = cases |> List.map (fun (test, tree) -> test, typedTree known tree)
        Tree.Switch(typedPlace known place, cases, Option.map (typedTree known) otherwise)

type private Version = { Method: Method; Original: Method; Known: Given }

type private Specialiser(chosen: HashSet<int>, firstId) =
    let versions = Dictionary<struct (int * Type list), Method>()
    let counts = Dictionary<int, int>()
    let waiting = Queue<Version>()
    let mutable lastId: int = firstId

    let version (original: Method) known kinds =
        let key = struct (original.Id, kinds)
        let count =
            match counts.TryGetValue original.Id with
            | true, count -> count
            | _ -> 0
        match versions.TryGetValue key with
        | true, found -> Some found
        | _ when count >= mostVersions -> None
        | _ ->
            counts[original.Id] <- count + 1
            lastId <- lastId + 1
            let parameters = original.Parameters |> List.map (typedParameter known)
            let made =
                Method(
                    lastId,
                    original.Home,
                    $"{original.Name}.{lastId}",
                    original.Owner,
                    parameters,
                    substitute known original.Result,
                    Captures = List.map (typedParameter known) original.Captures,
                    Guarded = original.Guarded
                )
            versions[key] <- made
            waiting.Enqueue { Method = made; Original = original; Known = known }
            Some made

    /// The version for these types, when all of them are known.
    let called known (method: Method) (given: Given) =
        let given = given |> Map.map (fun _ kind -> substitute known kind)
        if not (chosen.Contains method.Id) || method.IsValue || method.Imported then
            method, given
        else
            // A function inside another one has the types of that one too.
            let inside = (known, given) ||> Map.fold (fun all id kind -> Map.add id kind all)
            let kinds = method.Keys |> List.map (substitute inside)
            if List.forall isClosed kinds then
                match version method inside kinds with
                | Some made -> made, Map.empty
                | None -> method, given
            else
                method, given

    let rec typed known (code: Code) =
        let code = { changed (typed known) code with Type = substitute known code.Type }
        let operation =
            match code.Op with
            | Op.Call(method, given, items) ->
                let method, given = called known method given
                Op.Call(method, given, items)
            | Op.Closure(method, given) -> Op.Closure(called known method given)
            | Op.Value(method, given) -> Op.Value(called known method given)
            | Op.External(view, types, items) -> Op.External(view, List.map (substitute known) types, items)
            | Op.Let(parameter, value, body) -> Op.Let(typedParameter known parameter, value, body)
            | Op.Match(subject, tree, branches) ->
                let branches =
                    branches |> List.map (fun (parameters, body) -> List.map (typedParameter known) parameters, body)
                Op.Match(subject, typedTree known tree, branches)
            // every other form: it has no types of its own.
            | operation -> operation
        { code with Op = operation }

    member _.Run(methods: Method list) =
        for method in methods do
            if method.Keys.IsEmpty then method.Body <- typed Map.empty method.Body
        let made = List<Method>()
        while waiting.Count > 0 do
            let version = waiting.Dequeue()
            version.Method.Body <- typed version.Known version.Original.Body
            made.Add version.Method
        methods @ List.ofSeq made

let run (program: Program) : Program =
    let specialiser = Specialiser(takingAnyRecord program.Methods, program.Methods |> List.map _.Id |> List.fold max 0)
    { program with Methods = specialiser.Run program.Methods }
