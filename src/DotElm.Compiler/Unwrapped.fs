/// Leaves out the object of a type with one case that has one value, as `type Id = Id Int` is: a finished program has
/// the number itself. No Elm code can tell, but .NET code and what shows a value can, so a type that these may see
/// stays.
module internal DotElm.Compiler.Generate.Unwrapped

open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate.Flat

let rec private namesIn kind : GlobalName list =
    match kind with
    | Type.Named(name, items) -> name :: List.collect namesIn items
    | Type.Tuple items -> List.collect namesIn items
    | Type.Function(argument, result) -> namesIn argument @ namesIn result
    | Type.Record(fields, _) -> fields |> Map.toList |> List.collect (snd >> namesIn)
    | Type.Variable _
    | Type.Unit
    | Type.Poison _ -> []

/// These types and all that values of them can have in them.
let private within (types: Dictionary<GlobalName, TypeLayout>) (starts: GlobalName seq) =
    let found = HashSet<GlobalName>()
    let waiting = Stack<GlobalName> starts
    while waiting.Count > 0 do
        let name = waiting.Pop()
        if found.Add name then
            match types.TryGetValue name with
            | true, layout ->
                for _, kinds in layout.Info.Cases do
                    kinds |> List.collect namesIn |> List.iter waiting.Push
            | _ -> ()
    found

/// Whether the library function works on any value without looking at how it is made.
let private isBlind (view: string) =
    view.StartsWith("Elm.Kernel.", System.StringComparison.Ordinal)
    && not (view.StartsWith("Elm.Kernel.Debug.", System.StringComparison.Ordinal))

/// The types that something other than Elm code may see.
let private seen isRoot (program: Program) =
    let found = HashSet<GlobalName>()
    let see kind = namesIn kind |> List.iter (found.Add >> ignore)
    for method in program.Methods do
        if isRoot method then
            see method.Result
            method.Parameters |> List.iter (_.Type >> see)
        method.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.External(view, types, items) when not (isBlind view) ->
                see code.Type
                List.iter see types
                items |> List.iter (_.Type >> see)
            // every other form: it stays inside the program.
            | _ -> ())
    within program.Types found

/// `wrapped` has each type to leave out, with its parameters and the type of its value.
type private Bare(wrapped: Dictionary<GlobalName, TypeVariable list * Type>) =
    let rec bare kind =
        match kind with
        | Type.Named(name, items) ->
            match wrapped.TryGetValue name with
            | true, (parameters, kind) -> kind |> substitute (given parameters items) |> bare
            | _ -> Type.Named(name, List.map bare items)
        | Type.Tuple items -> Type.Tuple(List.map bare items)
        | Type.Function(argument, result) -> Type.Function(bare argument, bare result)
        | Type.Record(fields, tail) -> Type.Record(Map.map (fun _ kind -> bare kind) fields, tail)
        | Type.Variable _
        | Type.Unit
        | Type.Poison _ -> kind

    let isWrapper (constructor: Constructor) = wrapped.ContainsKey constructor.Type
    let rec barePlace place =
        match place with
        | Place.Subject -> place
        | Place.Part(whole, Step.Argument(constructor, _), _) when isWrapper constructor -> barePlace whole
        | Place.Part(whole, step, kind) -> Place.Part(barePlace whole, step, kind)
    let rec bareTree tree =
        match tree with
        | Tree.Leaf(branch, places) -> Tree.Leaf(branch, List.map barePlace places)
        | Tree.Switch(_, (Test.Case constructor, tree) :: _, _) when isWrapper constructor -> bareTree tree
        | Tree.Switch(place, cases, otherwise) ->
            let cases = cases |> List.map (fun (test, tree) -> test, bareTree tree)
            Tree.Switch(barePlace place, cases, Option.map bareTree otherwise)

    let methods = Dictionary<int, Method>()
    let bareMethod (method: Method) =
        match methods.TryGetValue method.Id with
        | true, found -> found
        | _ ->
            let made =
                Method(
                    method.Id,
                    method.Home,
                    method.Name,
                    method.Owner,
                    List.map (retypedParameter bare) method.Parameters,
                    bare method.Result,
                    Captures = List.map (retypedParameter bare) method.Captures,
                    Keys = List.map bare method.Keys,
                    Guarded = method.Guarded,
                    Definition = method.Definition,
                    Delayed = method.Delayed,
                    Imported = method.Imported
                )
            methods[method.Id] <- made
            made

    let rec bareCode (code: Code) =
        let code = code |> changed bareCode |> retyped bare
        let bareGiven = Map.map (fun _ kind -> bare kind)
        match code.Op with
        | Op.Case(constructor, [ item ]) when isWrapper constructor -> item
        | Op.Part(target, Step.Argument(constructor, _)) when isWrapper constructor -> target
        | Op.Match(subject, tree, branches) ->
            match bareTree tree, branches with
            | Tree.Leaf(_, [ Place.Subject ]), [ [ parameter ], body ] -> {
                code with
                    Op = Op.Let(parameter, subject, body)
              }
            | tree, _ -> { code with Op = Op.Match(subject, tree, branches) }
        | Op.Call(method, given, items) -> { code with Op = Op.Call(bareMethod method, bareGiven given, items) }
        | Op.Closure(method, given) -> { code with Op = Op.Closure(bareMethod method, bareGiven given) }
        | Op.Value(method, given) -> { code with Op = Op.Value(bareMethod method, bareGiven given) }
        // every other form: it makes no such object and refers to no method.
        | _ -> code

    member _.Method method = bareMethod method
    member _.Write(method: Method) = (bareMethod method).Body <- bareCode method.Body
    member _.Layout(layout: TypeLayout) =
        let cases = layout.Info.Cases |> List.map (fun (constructor, kinds) -> constructor, List.map bare kinds)
        { layout with Info = { layout.Info with Cases = cases } }

/// The program without such objects. Other code can call what `isRoot` says, so it sees the types of those.
let run isBound isRoot (program: Program) : Program =
    let seen = seen isRoot program
    let wrapped = Dictionary<GlobalName, TypeVariable list * Type>()
    for KeyValue(name, layout) in program.Types do
        match layout.Info.Cases with
        | [ _, [ kind ] ] when
            not (seen.Contains name || isBound name || program.Contents.ContainsKey name)
            && not ((within program.Types (namesIn kind)).Contains name)
            ->
            wrapped[name] <- (layout.Info.Parameters, kind)
        | _ -> ()

    if wrapped.Count = 0 then
        program
    else
        let bare = Bare wrapped
        List.iter bare.Write program.Methods
        let types = Dictionary<GlobalName, TypeLayout>()
        for KeyValue(name, layout) in program.Types do
            types[name] <- bare.Layout layout
        {
            Methods = List.map bare.Method program.Methods
            Values = List.map bare.Method program.Values
            Types = types
            Contents = Map.map (fun _ method -> bare.Method method) program.Contents
        }
