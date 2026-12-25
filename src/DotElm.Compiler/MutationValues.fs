/// Compare original and changed implementations without changing their nominal data types.
module internal DotElm.Compiler.MutationValues

open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Programs

let rec private rewrite names (expression: Expr) =
    let form =
        match expression.Form with
        | Form.Global(name, given) -> Form.Global(Map.tryFind name names |> Option.defaultValue name, given)
        | form -> Exprs.withChildren form (Exprs.children form |> List.map (rewrite names))
    { expression with Form = form }

/// The code without its places in the file, which a change moves.
let rec private unplaced (expression: Expr) = {
    expression with
        Site = 0
        Form = Exprs.withChildren expression.Form (Exprs.children expression.Form |> List.map unplaced)
}

/// The definitions that a change can make behave differently: the changed ones, and those that reach one of them.
let private affected own (original: Map<ModuleId, Module>) (changed: Map<ModuleId, Module>) =
    let definitions = [
        for home in own do
            yield! Definitions.ofModule original[home]
    ]
    let rec names (expression: Expr) = seq {
        match expression.Form with
        | Form.Global(name, _) -> name
        | _ -> ()
        yield! Seq.collect names (Exprs.children expression.Form)
    }
    let uses = definitions |> List.map (fun definition -> definition.Name, Set.ofSeq (names definition.Body))
    let isChanged (definition: Definition) =
        match Definitions.tryFindIn changed definition.Name with
        | Some(_, after) -> unplaced after.Body <> unplaced definition.Body
        | None -> true
    let rec grow found =
        let more =
            uses
            |> List.filter (fun (name, used) -> not (Set.contains name found) && not (Set.intersect used found).IsEmpty)
            |> List.map fst
        if more.IsEmpty then found else grow (Set.union found (Set.ofList more))
    definitions |> List.filter isChanged |> List.map _.Name |> Set.ofList |> grow

let private expr kind form = { Type = kind; Site = 0; Form = form }

/// True when values of the type can be compared exactly and generated: no functions, floats or type variables.
let rec private comparable (types: Map<GlobalName, TypeDefinition>) active kind =
    if Set.contains kind active then
        true
    else
        let active = Set.add kind active
        let each = comparable types active
        match kind with
        | Type.Function _
        | Type.Variable _ -> false
        | Type.Tuple items -> List.forall each items
        | Type.Record(fields, _) -> fields |> Map.forall (fun _ field -> each field)
        | Type.Named(name, arguments) ->
            match Language.primitive name, Map.tryFind name types with
            | Some Primitive.Float, _ -> false
            | _, Some definition ->
                definition.Cases
                |> List.forall (fun (_, fields) ->
                    List.forall (Types.instantiate definition.Parameters arguments >> each) fields)
            | _ -> List.forall each arguments
        | _ -> true

/// True when the expression reaches only definitions and primitives that compiled replay can run.
let rec private trusted (definitions: Map<GlobalName, Definition>) active (expression: Expr) =
    match expression.Form with
    | Form.External(view, _) -> ChecksPrimitives.views.Contains view
    | Form.Global(name, _) when not (Set.contains name active) ->
        Map.tryFind name definitions
        |> Option.exists (fun definition -> trusted definitions (Set.add name active) definition.Body)
    | _ -> Exprs.children expression.Form |> List.forall (trusted definitions active)

/// True when a rule applies somewhere inside the type, so its values need that rule to be valid inputs.
let rec private nestedRules (rules: ChecksRules.Rule list) (types: Map<GlobalName, TypeDefinition>) active kind =
    let direct = rules |> List.exists (fun rule -> rule.Target = kind)
    if direct then
        true
    elif Set.contains kind active then
        false
    else
        let each = nestedRules rules types (Set.add kind active)
        match kind with
        | Type.Tuple items -> List.exists each items
        | Type.Record(fields, _) -> fields |> Map.exists (fun _ field -> each field)
        | Type.Named(name, arguments) ->
            match Map.tryFind name types with
            | Some definition ->
                definition.Cases
                |> List.exists (fun (_, fields) ->
                    List.exists (Types.instantiate definition.Parameters arguments >> each) fields)
            | None -> List.exists each arguments
        | _ -> false

/// Copies the original modules under new names beside the changed ones, so both can be called in one program.
let private withOriginals (rules: ChecksRules.Prepared) definitions own (changed: Map<ModuleId, Module>) =
    let rec cloneHome (home: ModuleId) : ModuleId =
        let candidate = { home with Name = "$MutationOriginal" :: home.Name }
        if changed |> Map.containsKey candidate then cloneHome candidate else candidate
    let homes = own |> Set.toList |> List.map (fun home -> home, cloneHome home) |> Map.ofList
    let names =
        definitions
        |> Map.keys
        |> Seq.filter (fun (name: GlobalName) -> own |> Set.contains name.Module)
        |> Seq.map (fun name -> name, { name with Module = homes[name.Module] })
        |> Map.ofSeq
    let renamed (definition: Definition) = {
        definition with
            Name = names[definition.Name]
            Body = rewrite names definition.Body
    }
    let clone (owner: Module) cloned = {
        owner with
            Id = cloned
            Types = []
            Conditions = []
            Invariants = []
            Definitions =
                owner.Definitions |> List.map (fun (recursive, members) -> recursive, List.map renamed members)
    }
    let clones =
        rules.Modules
        |> Map.toList
        |> List.choose (fun (home, owner) ->
            Map.tryFind home homes |> Option.map (fun cloned -> cloned, clone owner cloned))
    names, List.fold (fun modules (home, owner) -> Map.add home owner modules) changed clones

/// `original arguments == changed arguments`, under the function's requires and the rules of its argument types.
let private sameLaw
    (contracts: ChecksContracts.Prepared)
    (rules: ChecksRules.Rule list)
    (names: Map<GlobalName, GlobalName>)
    (definition: Definition)
    =
    let boolean = ChecksInput.boolType
    let arguments, result = Arrows.split definition.Body.Type
    let parameters =
        arguments
        |> List.mapi (fun index kind -> { Local = 9000000 + index; Name = $"argument{index + 1}"; Type = kind })
    let values = parameters |> List.map (fun parameter -> expr parameter.Type (Form.Local(parameter.Local, [])))
    let call name = expr result (Form.Apply(expr definition.Body.Type (Form.Global(name, [])), values))
    let equality = expr (Arrows.make [ result; result ] boolean) (Form.External("Elm.Kernel.Utils.equal", [ result ]))
    let same = expr boolean (Form.Apply(equality, [ call names[definition.Name]; call definition.Name ]))
    let requires =
        Map.tryFind definition.Name contracts.Premises
        |> Option.map (fun premise -> expr boolean (Form.Apply(rewrite names premise, values)))
        |> Option.toList
    let ruleOf value (rule: ChecksRules.Rule) =
        let check = expr rule.Definition.Body.Type (Form.Global(names[rule.Definition.Name], []))
        expr boolean (Form.Apply(check, [ value ]))
    let valid =
        List.zip arguments values
        |> List.collect (fun (kind, value) ->
            rules |> List.filter (fun rule -> rule.Target = kind) |> List.map (ruleOf value))
    let truth = expr boolean (Form.Constant(Constant.Bool true))
    let body = List.foldBack (fun premise body -> expr boolean (Form.If(premise, body, truth))) (requires @ valid) same
    let body = if parameters.IsEmpty then body else expr (Arrows.make arguments boolean) (Form.Lambda(parameters, body))
    let name = { definition.Name with Name = "$mutationSame/" + definition.Name.Name }
    { Name = name; Quantified = []; Body = body }

/// The claim that a law holds, for the replay to look for an input that breaks it.
let private asserted (owner: Module) (law: Definition) : Checks.Answer = {
    Property = law.Name
    Verdict = Checks.Verdict.Proved
    Counterexample = None
    Diagnostic = {
        Id = law.Name.Name
        Code = "Q001"
        Path = owner.Path
        Range =
            let start = { Offset = 0; Line = 1; Column = 1 }
            { Start = start; End = start }
        Expected = "the same result as before the change"
        Found = ""
        Hint = ""
        Related = []
    }
    Samples = 0
    Met = 0
    Bound = None
    Reason = None
    Lemmas = []
    StandsAlone = false
}

/// For each exposed function that a change can reach, runs original and changed side by side on generated inputs.
let compare
    library
    contents
    (own: Set<ModuleId>)
    (original: Map<ModuleId, Module>)
    (changed: Map<ModuleId, Module>)
    seed
    surroundings
    =
    let contracts, rules = MutationReplay.prepare original
    let definitions =
        rules.Modules
        |> Map.values
        |> Seq.collect Definitions.ofModule
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq
    let types =
        original
        |> Map.values
        |> Seq.collect _.Types
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq
    let names, combined = withOriginals rules definitions own changed
    let hasDirect kind = rules.Rules |> List.exists (fun rule -> rule.Target = kind)
    let affected = affected own original changed
    let eligible (owner: Module) (definition: Definition) =
        let arguments, result = Arrows.split definition.Body.Type
        affected.Contains definition.Name
        && owner.Exports.Contains definition.Name.Name
        && definition.Quantified.IsEmpty
        && List.forall (comparable types Set.empty) (result :: arguments)
        && trusted definitions Set.empty definition.Body
        && arguments |> List.forall (fun kind -> not (nestedRules rules.Rules types Set.empty kind) || hasDirect kind)
    [
        for home in own do
            let owner = original[home]
            for definition in Definitions.ofModule owner |> List.filter (eligible owner) do
                match Definitions.tryFindIn changed definition.Name with
                | Some(_, mutant) when mutant.Body.Type = definition.Body.Type ->
                    let law = sameLaw contracts rules.Rules names definition
                    let updated = { combined[home] with Definitions = combined[home].Definitions @ [ false, [ law ] ] }
                    let answer = asserted owner law
                    let report: Checks.Report = { Answers = [ answer ]; Replayed = 0; Reused = 0; Notice = None }
                    yield!
                        MutationReplay.inspect
                            library
                            contents
                            (MutationReplay.assumed rules)
                            (combined.Add(home, updated))
                            report
                            seed
                            "difference"
                            surroundings
                | _ -> ()
    ]
