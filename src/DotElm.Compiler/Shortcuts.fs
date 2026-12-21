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

let rec private needs (item: Expr) =
    match item.Form with
    | Form.External(view, _) when view = foldReversed -> true
    | form -> Exprs.children form |> List.exists needs

/// What was made of each module, so that an unchanged module stays the same object and its image is reused.
let private made = ConditionalWeakTable<Module, Module>()

let private apply (scheme: Scheme) (item: Module) =
    let definitions =
        item.Definitions
        |> List.map (fun (recursive, members) ->
            recursive, members |> List.map (fun definition -> { definition with Body = rewrite definition.Body }))
    if definitions |> List.exists (snd >> List.exists (fun definition -> needs definition.Body)) then
        { item with Definitions = definitions; Externals = item.Externals.Add(foldReversed, scheme) }
    else
        item

/// The modules to compile, when the libraries have what the shorter expressions call.
let run (library: Generate.Library.Library) (modules: Map<ModuleId, Module>) : Map<ModuleId, Module> =
    let foldl =
        modules
        |> Map.tryFindKey (fun id _ -> isList id)
        |> Option.bind (fun home -> Definitions.tryFindIn modules { Module = home; Name = "foldl" })
    match foldl with
    | Some(_, definition) when library.Functions.ContainsKey foldReversed ->
        let scheme = { Variables = definition.Quantified; Body = definition.Body.Type }
        modules |> Map.map (fun _ item -> made.GetValue(item, fun item -> apply scheme item))
    | _ -> modules
