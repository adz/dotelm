/// Checks one module against what the modules it imports offer.
module DotElm.Compiler.Checking.Checker

open DotElm.Compiler
open DotElm.Compiler.Checking

/// Adds what the parser could not read, so that names it may have defined are not called unknown.
let internal withSyntax (report: ParseReport) (context: ModuleContext) : ModuleContext =
    let problems = Diagnostics.syntax context.Source.Path report.Errors
    {
        context with
            Problems = problems @ context.Problems
            Damage = report.Damage |> List.map (fun damage -> damage, [ problems[damage.ErrorIndex].Id ])
    }

/// What a module exposes may not show a type of a module that is hidden: whoever uses it could not name that type.
let private leaks (context: ModuleContext) (origins: Map<OriginKey, Related>) (contract: Interface) =
    let collector = Diagnostics.Collector(context.Source.Path, [])
    let check key (name: string) kinds =
        for kind in Interfaces.mentioned kinds |> Seq.sort do
            if context.Hidden.Contains kind.Module then
                let shown = String.concat "." (kind.Module.Name @ [ kind.Name ])
                collector.Report "R021" origins[key].Range "only types of the library's own" $"{name}, which shows {shown}" []
                |> ignore
    if not context.Hidden.IsEmpty then
        for KeyValue(name, info) in contract.Values do
            match info.Kind with
            | ValueKind.Definition
            | ValueKind.External _ -> check (OriginKey.Value info.Name) name [ info.Scheme.Body ]
            // Its type says it.
            | ValueKind.Constructor _
            | ValueKind.RecordConstructor _ -> ()
        for KeyValue(name, info) in contract.Types do
            match info.Shape with
            | TypeShape.Alias body -> check (OriginKey.Type info.Name) name [ body ]
            | TypeShape.Union cases -> check (OriginKey.Type info.Name) name (cases |> List.collect _.Arguments)
            | TypeShape.Opaque
            | TypeShape.Intrinsic -> ()
    collector.All

/// Also gives all that was found out about the module, whatever errors it has.
let internal examine (context: ModuleContext) (tree: Module) : Candidate * CheckResult =
    let resolved = Resolve.run context tree
    let inferred = Infer.run resolved.Value
    let candidate = inferred.Value
    let diagnostics = resolved.Diagnostics @ inferred.Diagnostics @ Coverage.check candidate |> Diagnostics.arrange
    let origins = resolved.Value.Origins
    // A module can be without errors of its own and still depend on one that has some.
    let unknown = [
        yield! candidate.Unknowns
        for KeyValue(_, info) in resolved.Value.Types do
            match info.Shape with
            | TypeShape.Alias body -> yield! ResolveTypes.poisonOf body
            | TypeShape.Union cases ->
                for case in cases do
                    yield! List.collect ResolveTypes.poisonOf case.Arguments
            | TypeShape.Opaque
            | TypeShape.Intrinsic -> ()
        for KeyValue(_, info) in resolved.Value.StaticValues do
            yield! ResolveTypes.poisonOf info.Scheme.Body
    ]
    let contract =
        if diagnostics.IsEmpty && unknown.IsEmpty then Some(Interfaces.create candidate) else None
    let leaked = contract |> Option.map (leaks context origins) |> Option.defaultValue []
    let diagnostics = diagnostics @ leaked
    candidate,
    match contract with
    | Some contract when leaked.IsEmpty ->
        {
            Checked =
                Some {
                    Source = context.Source
                    Primitives = context.Primitives
                    Groups = candidate.Groups
                    Variables = candidate.Variables
                    Schemes = candidate.Schemes
                    Quantifiers = candidate.Quantifiers
                    Instantiations = candidate.Instantiations
                    Interface = contract
                    Types = resolved.Value.Types
                }
            Dependency = Dependency.Ready contract
            Diagnostics = []
            Origins = origins
        }
    | _ ->
        {
            Checked = None
            Diagnostics = diagnostics
            Origins = origins
            Dependency =
                Dependency.Blocked(
                    context.Source.Id,
                    (if context.Damage.IsEmpty then Some(Resolve.surface context.Source.Id tree) else None),
                    List.distinct ((diagnostics |> List.map _.Id) @ unknown)
                )
        }

let checkModule (context: ModuleContext) (tree: Module) : CheckResult = snd (examine context tree)
