/// Compare original and changed implementations without changing their nominal data types.
module internal Termacy.Elm.Compiler.MutationValues

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

let rec private rewrite names (expression: Expr) =
    let descend = rewrite names
    let form =
        match expression.Form with
        | Form.Global(name, given) -> Form.Global(Map.tryFind name names |> Option.defaultValue name, given)
        | Form.Tuple items -> Form.Tuple(List.map descend items)
        | Form.List items -> Form.List(List.map descend items)
        | Form.Record fields -> Form.Record(fields |> List.map (fun (name, value) -> name, descend value))
        | Form.Update(record, fields) -> Form.Update(descend record, fields |> List.map (fun (name, value) -> name, descend value))
        | Form.Part(value, step) -> Form.Part(descend value, step)
        | Form.Lambda(parameters, body) -> Form.Lambda(parameters, descend body)
        | Form.Apply(head, arguments) -> Form.Apply(descend head, List.map descend arguments)
        | Form.Negate value -> Form.Negate(descend value)
        | Form.If(condition, whenTrue, whenFalse) -> Form.If(descend condition, descend whenTrue, descend whenFalse)
        | Form.Let(group, body) -> Form.Let({ group with Bindings = group.Bindings |> List.map (fun binding -> { binding with Body = descend binding.Body }) }, descend body)
        | Form.Match(subject, tree, branches) -> Form.Match(descend subject, tree, branches |> List.map (fun branch -> { branch with Body = descend branch.Body }))
        | unchanged -> unchanged
    { expression with Form = form }

let compare library contents own original changed (example: Checks.Answer) seed =
    let contracts, rules = MutationReplay.prepare original
    let definitions = rules.Modules |> Map.values |> Seq.collect Definitions.ofModule |> Seq.map (fun definition -> definition.Name, definition) |> Map.ofSeq
    let types = original |> Map.values |> Seq.collect _.Types |> Seq.map (fun definition -> definition.Name, definition) |> Map.ofSeq
    let rec inspectType active kind =
        if Set.contains kind active then true
        else
            let active = Set.add kind active
            match kind with
            | Type.Function _ -> false
            | Type.Tuple items -> List.forall (inspectType active) items
            | Type.Record(fields, _) -> fields |> Map.forall (fun _ field -> inspectType active field)
            | Type.Named(name, arguments) ->
                match Language.primitive name, Map.tryFind name types with
                | Some Primitive.Float, _ -> false
                | _, Some definition -> definition.Cases |> List.forall (fun (_, fields) -> List.forall (Types.instantiate definition.Parameters arguments >> inspectType active) fields)
                | _ -> List.forall (inspectType active) arguments
            | Type.Variable _ -> false
            | _ -> true
    let rec trusted active (expression: Expr) =
        match expression.Form with
        | Form.External(view, _) -> ChecksPrimitives.views.Contains view
        | Form.Global(name, _) when not (Set.contains name active) ->
            Map.tryFind name definitions |> Option.exists (fun definition -> trusted (Set.add name active) definition.Body)
        | _ -> Exprs.children expression.Form |> List.forall (trusted active)
    let rec cloneHome home =
        let candidate = { home with Name = "$MutationOriginal" :: home.Name }
        if changed |> Map.containsKey candidate then cloneHome candidate else candidate
    let homes = own |> Set.toList |> List.map (fun home -> home, cloneHome home) |> Map.ofList
    let names = definitions |> Map.keys |> Seq.filter (fun name -> own |> Set.contains name.Module) |> Seq.map (fun name -> name, { name with Module = homes[name.Module] }) |> Map.ofSeq
    let clones =
        rules.Modules |> Map.toList |> List.choose (fun (home, owner) ->
            Map.tryFind home homes |> Option.map (fun cloned ->
                cloned,
                { owner with Id = cloned; Types = []; Conditions = []; Invariants = []
                             Definitions = owner.Definitions |> List.map (fun (recursive, members) -> recursive, members |> List.map (fun definition -> { definition with Name = names[definition.Name]; Body = rewrite names definition.Body })) }))
    let combined = List.fold (fun modules (home, owner) -> Map.add home owner modules) changed clones
    let expr kind form = { Type = kind; Site = 0; Form = form }
    let boolean = ChecksInput.boolType
    let truth = expr boolean (Form.Constant(Constant.Bool true))
    let guarded premise body = expr boolean (Form.If(premise, body, truth))
    let directRules kind = rules.Rules |> List.filter (fun rule -> rule.Target = kind)
    let rec nestedRules active kind =
        if not (directRules kind).IsEmpty then true
        elif Set.contains kind active then false
        else
            let active = Set.add kind active
            match kind with
            | Type.Tuple items -> List.exists (nestedRules active) items
            | Type.Record(fields, _) -> fields |> Map.exists (fun _ field -> nestedRules active field)
            | Type.Named(name, arguments) ->
                match Map.tryFind name types with
                | Some definition -> definition.Cases |> List.exists (fun (_, fields) -> List.exists (Types.instantiate definition.Parameters arguments >> nestedRules active) fields)
                | None -> List.exists (nestedRules active) arguments
            | _ -> false
    [
        for home in own do
            let owner = original[home]
            for definition in Definitions.ofModule owner do
                let arguments, result = Arrows.split definition.Body.Type
                if owner.Exports.Contains definition.Name.Name && definition.Quantified.IsEmpty && List.forall (inspectType Set.empty) (result :: arguments) && trusted Set.empty definition.Body && (arguments |> List.forall (fun kind -> not (nestedRules Set.empty kind) || not (directRules kind).IsEmpty)) then
                    match Definitions.tryFindIn changed definition.Name with
                    | Some(_, mutant) when mutant.Body.Type = definition.Body.Type ->
                        let parameters = arguments |> List.mapi (fun index kind -> { Local = 9000000 + index; Name = $"argument{index + 1}"; Type = kind })
                        let values = parameters |> List.map (fun parameter -> expr parameter.Type (Form.Local(parameter.Local, [])))
                        let call name = expr result (Form.Apply(expr definition.Body.Type (Form.Global(name, [])), values))
                        let equality = expr (Arrows.make [ result; result ] boolean) (Form.External("Elm.Kernel.Utils.equal", [ result ]))
                        let same = expr boolean (Form.Apply(equality, [ call names[definition.Name]; call definition.Name ]))
                        let premises =
                            (Map.tryFind definition.Name contracts.Premises |> Option.map (fun premise -> expr boolean (Form.Apply(rewrite names premise, values))) |> Option.toList)
                            @ (List.zip arguments values |> List.collect (fun (kind, value) -> directRules kind |> List.map (fun rule -> expr boolean (Form.Apply(expr rule.Definition.Body.Type (Form.Global(names[rule.Definition.Name], [])), [ value ])))))
                        let body = List.foldBack guarded premises same
                        let body = if parameters.IsEmpty then body else expr (Arrows.make arguments boolean) (Form.Lambda(parameters, body))
                        let name = { definition.Name with Name = "$mutationSame/" + definition.Name.Name }
                        let law = { Name = name; Quantified = []; Body = body }
                        let updated = { combined[home] with Definitions = combined[home].Definitions @ [ false, [ law ] ] }
                        let report = { Checks.Report.Answers = [ { example with Property = name; Verdict = Checks.Verdict.Proved; Counterexample = None } ]; Replayed = 0; Reused = 0; Notice = None }
                        yield! MutationReplay.inspect library contents (combined.Add(home, updated)) report seed "difference"
                    | _ -> ()
    ]
