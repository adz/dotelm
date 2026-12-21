/// Expressions that compiled code works out in fewer steps than they are written with. The value, the faults and the
/// order of calls stay the same. Proofs read the original.
module internal DotElm.Compiler.Shortcuts

open System
open System.Runtime.CompilerServices
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

/// elm/core's `List`, whichever version the program uses. A package's name here ends with its version.
let private isList (id: ModuleId) = id.Name = [ "List" ] && id.Package.StartsWith("elm/core@", StringComparison.Ordinal)

/// Folds from the last item, without a reversed copy. Its type is that of `foldl`.
let private foldReversed = "Elm.Kernel.List.foldReversed"

/// `List.foldl f start (List.reverse items)`. elm/core's `foldr` is this beyond about 2,000 items, and its `map` and
/// `filter` are made of `foldr`.
let rec private rewrite (item: Expr) =
    let form = Exprs.withChildren item.Form (Exprs.children item.Form |> List.map rewrite)
    match form with
    | Form.Apply({ Form = Form.Global(folded, types) } as head,
                 [ step; start; { Form = Form.Apply({ Form = Form.Global(reversed, _) }, [ items ]) } ]) when
        isList folded.Module && folded.Name = "foldl" && reversed = { folded with Name = "reverse" }
        ->
        let head = { head with Form = Form.External(foldReversed, types) }
        { item with Form = Form.Apply(head, [ step; start; items ]) }
    | _ -> { item with Form = form }

/// Functions of elm/core's `List` that have a loop of their own, by name, with what runs instead of their bodies.
let private loops =
    Map.ofList [
        "foldl", "Elm.Kernel.List.foldl"
        "foldr", foldReversed
        "map", "Elm.Kernel.List.map"
        "filter", "Elm.Kernel.List.filter"
        "length", "Elm.Kernel.List.length"
        "reverse", "Elm.Kernel.List.reverse"
    ]

let private signature (definition: Definition) = { Variables = definition.Quantified; Body = definition.Body.Type }

/// The definition with its body replaced by one call that takes the same arguments.
let private looped view (definition: Definition) =
    match definition.Body.Form with
    | Form.Lambda(parameters, body) ->
        let types = definition.Quantified |> List.map (fun variable -> Type.Variable variable.Id)
        let head = { definition.Body with Form = Form.External(view, types) }
        let given =
            parameters
            |> List.map (fun parameter -> { body with Type = parameter.Type; Form = Form.Local(parameter.Local, []) })
        let call = { body with Form = Form.Apply(head, given) }
        { definition with Body = { definition.Body with Form = Form.Lambda(parameters, call) } }
    | _ -> definition

let rec private needs (item: Expr) =
    match item.Form with
    | Form.External(view, _) when view = foldReversed -> true
    | form -> Exprs.children form |> List.exists needs

/// What was made of each module, so that an unchanged module stays the same object and its image is reused.
let private made = ConditionalWeakTable<Module, Module>()

let private apply (scheme: Scheme) (item: Module) =
    let shorter (definition: Definition) =
        match Map.tryFind definition.Name.Name loops with
        | Some view when isList item.Id -> looped view definition
        | _ -> { definition with Body = rewrite definition.Body }
    let definitions = item.Definitions |> List.map (fun (recursive, members) -> recursive, List.map shorter members)
    let externals =
        if isList item.Id then
            Definitions.ofModule item
            |> List.fold
                (fun (externals: Map<string, Scheme>) definition ->
                    match Map.tryFind definition.Name.Name loops with
                    | Some view -> externals.Add(view, signature definition)
                    | None -> externals)
                item.Externals
        else
            item.Externals
    if definitions |> List.exists (snd >> List.exists (fun definition -> needs definition.Body)) then
        { item with Definitions = definitions; Externals = externals.Add(foldReversed, scheme) }
    else
        item

/// The modules to compile, when the libraries have what the shorter expressions call.
let run (library: Generate.Library.Library) (modules: Map<ModuleId, Module>) : Map<ModuleId, Module> =
    let foldl =
        modules
        |> Map.tryFindKey (fun id _ -> isList id)
        |> Option.bind (fun home -> Definitions.tryFindIn modules { Module = home; Name = "foldl" })
    match foldl with
    | Some(_, definition) when loops.Values |> Seq.forall library.Functions.ContainsKey ->
        modules |> Map.map (fun _ item -> made.GetValue(item, fun item -> apply (signature definition) item))
    | _ -> modules
