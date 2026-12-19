/// Checks one module against what the modules it imports offer.
module Termacy.Elm.Compiler.Checking.Checker

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

let checkModule (context: ModuleContext) (tree: Module) : CheckResult =
    let resolved = Resolve.run context tree
    let inferred = Infer.run resolved.Value
    let candidate = inferred.Value
    let diagnostics =
        resolved.Diagnostics @ inferred.Diagnostics @ Coverage.check candidate
        |> List.distinctBy _.Id |> Diagnostics.arrange
    let origins = resolved.Value.Origins
    // A module can be without errors of its own and still depend on one that has some.
    let unknown =
        [ yield! candidate.Unknowns
          for KeyValue(_, info) in resolved.Value.Types do
              match info.Shape with
              | TypeShape.Alias body -> yield! ResolveTypes.poisonOf body
              | TypeShape.Union cases -> for case in cases do yield! List.collect ResolveTypes.poisonOf case.Arguments
              | TypeShape.Opaque | TypeShape.Intrinsic -> ()
          for KeyValue(_, info) in resolved.Value.StaticValues do yield! ResolveTypes.poisonOf info.Scheme.Body ]
    if diagnostics.IsEmpty && unknown.IsEmpty then
        let contract = Interfaces.create candidate
        { Checked =
            Some { Source = context.Source; Primitives = context.Primitives; Groups = candidate.Groups
                   Variables = candidate.Variables; Schemes = candidate.Schemes; Quantifiers = candidate.Quantifiers
                   Instantiations = candidate.Instantiations; Interface = contract; Types = resolved.Value.Types }
          Dependency = Dependency.Ready contract; Diagnostics = []; Origins = origins }
    else
        { Checked = None; Diagnostics = diagnostics; Origins = origins
          Dependency = Dependency.Blocked(context.Source.Id, Some(Resolve.surface context.Source.Id tree), List.distinct ((diagnostics |> List.map _.Id) @ unknown)) }
