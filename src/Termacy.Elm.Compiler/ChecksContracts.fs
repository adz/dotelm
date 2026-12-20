/// Contracts are ordinary Elm values; only their annotated declarations create proof obligations.
module internal Termacy.Elm.Compiler.ChecksContracts

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

let private arrows kind =
    let rec go args = function Type.Function(a, b) -> go (a :: args) b | result -> List.rev args, result
    go [] kind

let private annotated (annotation: Located<TypeSyntax>) =
    match annotation.Value with
    | TypeName name -> List.tryLast name.Value = Some "Contract"
    | _ -> false

let rec references (item: Expr) : Set<GlobalName> =
    let all items = items |> List.map references |> Set.unionMany
    match item.Form with
    | Form.Global(name, _) -> Set.singleton name
    | Form.Apply(head, args) -> all (head :: args)
    | Form.Lambda(_, body) | Form.Negate body | Form.Part(body, _) -> references body
    | Form.Tuple items | Form.List items -> all items
    | Form.Record fields -> all (List.map snd fields)
    | Form.Update(value, fields) -> all (value :: List.map snd fields)
    | Form.If(a, b, c) -> all [ a; b; c ]
    | Form.Let(group, body) -> all (body :: List.map (fun (b: Binding) -> b.Body) group.Bindings)
    | Form.Match(subject, _, branches) -> all (subject :: List.map (fun (b: Branch) -> b.Body) branches)
    | _ -> Set.empty

let hasContracts (modules: Map<ModuleId, Module>) =
    modules |> Map.exists (fun _ m -> m.Annotations |> Map.exists (fun _ a -> annotated a))

type Contract = { Declaration: Definition; Function: Definition; Requires: Expr; Ensures: Expr }
type Prepared =
    { Modules: Map<ModuleId, Module>; Forced: Set<GlobalName>; Contracts: Contract list; Problems: ChecksRules.Problem list
      Consistency: Map<GlobalName, GlobalName>; Safety: Map<GlobalName, GlobalName>; Depends: Map<GlobalName, Set<GlobalName>>
      Premises: Map<GlobalName, Expr> }

let prepare (modules: Map<ModuleId, Module>) =
    let definitions = modules |> Map.values |> Seq.collect (fun m -> m.Definitions |> List.collect snd) |> Seq.map (fun d -> d.Name, d) |> Map.ofSeq
    let contracts = ResizeArray<Contract>()
    let problems = ResizeArray<ChecksRules.Problem>()
    for KeyValue(_, owner) in modules do
        for KeyValue(name, annotation) in owner.Annotations do
            if annotated annotation then
                let definition = definitions[name]
                let invalid reason = problems.Add { Definition = definition; Reason = reason; Hint = "Use Contract.for1 through for4 with a concrete top-level function and a record of requires and ensures predicates." }
                match definition.Body.Form with
                | Form.Apply({ Form = Form.Global(builder, _) }, [ { Form = Form.Global(target, _) }; { Form = Form.Record fields } ]) when builder.Module.Name = [ "Contract" ] && List.contains builder.Name [ "for1"; "for2"; "for3"; "for4" ] ->
                    match Map.tryFind target definitions, List.tryFind (fst >> (=) "requires") fields, List.tryFind (fst >> (=) "ensures") fields with
                    | Some fn, Some(_, requires), Some(_, ensures) when fn.Quantified.IsEmpty && not (fst (arrows fn.Body.Type)).IsEmpty ->
                        contracts.Add { Declaration = definition; Function = fn; Requires = requires; Ensures = ensures }
                    | _ -> invalid "Contract expects a concrete top-level function and both predicates"
                | _ -> invalid "Contract's first argument must be a top-level function, not a lambda, partial application or computed value"
    let mutable made = modules
    let mutable forced = Set.empty
    let mutable consistency = Map.empty
    let mutable safety = Map.empty
    let mutable depends = Map.empty
    let mutable premises = Map.empty
    let mutable next = 2000000
    let fresh () = next <- next + 1; next
    let expr site kind form : Expr = { Type = kind; Site = site; Form = form }
    let call site (head: Expr) args =
        let result = (head.Type, args) ||> List.fold (fun kind _ -> match kind with Type.Function(_, rest) -> rest | _ -> kind)
        expr site result (Form.Apply(head, args))
    let truth site = expr site ChecksInput.boolType (Form.Constant(Constant.Bool true))
    let guarded site condition body = expr site ChecksInput.boolType (Form.If(condition, body, truth site))
    let conjunction site conditions =
        List.foldBack (fun condition rest -> expr site ChecksInput.boolType (Form.If(condition, rest, expr site ChecksInput.boolType (Form.Constant(Constant.Bool false))))) conditions (truth site)
    let emit forcedProperty (definition: Definition) =
        let owner = made[definition.Name.Module]
        made <- made.Add(owner.Id, { owner with Definitions = owner.Definitions @ [ false, [ definition ] ]; Exports = if forcedProperty then owner.Exports.Add definition.Name.Name else owner.Exports })
        if forcedProperty then forced <- forced.Add definition.Name
    let lambda site parameters body =
        if List.isEmpty parameters then body
        else expr site (List.foldBack (fun (p: Parameter) rest -> Type.Function(p.Type, rest)) parameters body.Type) (Form.Lambda(parameters, body))
    let contracts = contracts |> Seq.map (fun contract ->
        let predicate label body =
            let name = { contract.Declaration.Name with Name = "$" + label + "/" + contract.Declaration.Name.Name }
            emit false { Name = name; Quantified = []; Body = body }
            expr body.Site body.Type (Form.Global(name, []))
        { contract with Requires = predicate "requires" contract.Requires; Ensures = predicate "ensures" contract.Ensures }) |> Seq.toList
    let byFunction = contracts |> List.groupBy (fun c -> c.Function.Name) |> Map.ofList
    let requireArgs (contract: Contract) args = args |> List.truncate (fst (arrows contract.Requires.Type)).Length
    for contract in contracts do
        let declaration = contract.Declaration
        let home = declaration.Name.Module
        let site = declaration.Body.Site
        let parameters = fst (arrows contract.Function.Body.Type) |> List.mapi (fun i kind -> { Local = fresh (); Name = $"arg{i + 1}"; Type = kind })
        let args = parameters |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))
        let requires = byFunction[contract.Function.Name] |> List.map (fun c -> call site c.Requires (requireArgs c args)) |> conjunction site
        let actual = call site (expr site contract.Function.Body.Type (Form.Global(contract.Function.Name, []))) (requireArgs contract args)
        // Binding the result retains evaluation even when the postcondition ignores it.
        let result = { Local = fresh (); Name = "result"; Quantified = []; Body = actual }
        let ensures = call site contract.Ensures (requireArgs contract args @ [ expr site actual.Type (Form.Local(result.Local, [])) ])
        let check = expr site ChecksInput.boolType (Form.Let({ Recursive = false; Bindings = [ result ] }, ensures))
        let guarded = guarded site requires check
        let kind = List.foldBack (fun (p: Parameter) rest -> Type.Function(p.Type, rest)) parameters ChecksInput.boolType
        let name = { Module = home; Name = contract.Function.Name.Name + "/" + declaration.Name.Name }
        let definition = { Name = name; Quantified = []; Body = expr site kind (Form.Lambda(parameters, guarded)) }
        emit true definition
        depends <- depends.Add(name, Set.singleton contract.Function.Name)
        let safeName = { declaration.Name with Name = "$requiresSafe/" + declaration.Name.Name }
        let predicate = call site contract.Requires (requireArgs contract args)
        let evaluated = { Local = fresh (); Name = "condition"; Quantified = []; Body = predicate }
        emit true { Name = safeName; Quantified = []; Body = lambda site parameters (expr site ChecksInput.boolType (Form.Let({ Recursive = false; Bindings = [ evaluated ] }, truth site))) }
        safety <- safety.Add(safeName, contract.Function.Name)
    for KeyValue(target, cs) in byFunction do
        let first = cs.Head
        let site = first.Declaration.Body.Site
        let parameters = fst (arrows first.Function.Body.Type) |> List.mapi (fun i kind -> { Local = fresh (); Name = $"arg{i + 1}"; Type = kind })
        let args = parameters |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))
        let premise = cs |> List.map (fun c -> call site c.Requires (requireArgs c args)) |> conjunction site
        let name = { first.Declaration.Name with Name = "$requiresInhabited/" + first.Declaration.Name.Name }
        let negated = expr site ChecksInput.boolType (Form.If(premise, expr site ChecksInput.boolType (Form.Constant(Constant.Bool false)), truth site))
        emit true { Name = name; Quantified = []; Body = lambda site parameters negated }
        consistency <- consistency.Add(name, target)
        let premiseName = { target with Name = "$requiresAll/" + target.Name }
        let targetSite = first.Function.Body.Site
        let targetArgs = args |> List.map (fun arg -> { arg with Site = targetSite })
        let targetPremise = cs |> List.map (fun c -> call targetSite { c.Requires with Site = targetSite } (requireArgs c targetArgs)) |> conjunction targetSite
        let body = lambda targetSite parameters targetPremise
        emit false { Name = premiseName; Quantified = []; Body = body }
        premises <- premises.Add(target, expr targetSite body.Type (Form.Global(premiseName, [])))
    // Each syntactic use gets a path-sensitive obligation. A function escaping as a value is
    // checked for every remaining argument rather than silently trusting a later application.
    let predicateOwners = contracts |> List.collect (fun c ->
        [ match c.Requires.Form with Form.Global(name, _) -> yield name, (c, false) | _ -> ()
          match c.Ensures.Form with Form.Global(name, _) -> yield name, (c, true) | _ -> () ]) |> Map.ofList
    let inspected = modules |> Map.map (fun id owner ->
        let predicates = made[id].Definitions |> List.collect snd |> List.filter (fun d -> predicateOwners.ContainsKey d.Name)
        { owner with Definitions = owner.Definitions @ [ false, predicates ] })
    for KeyValue(_, owner) in inspected do
        for _, members in owner.Definitions do
            for definition in members do
                if not (contracts |> List.exists (fun c -> c.Declaration.Name = definition.Name)) then
                    let parameters, body = match definition.Body.Form with Form.Lambda(ps, body) -> ps, body | _ -> [], definition.Body
                    let remaining = fst (arrows body.Type) |> List.mapi (fun i kind -> { Local = fresh (); Name = $"arg{parameters.Length + i + 1}"; Type = kind })
                    let body = if remaining.IsEmpty then body else call body.Site body (remaining |> List.map (fun p -> expr body.Site p.Type (Form.Local(p.Local, []))))
                    let parameters = parameters @ remaining
                    let rootArgs = parameters |> List.map (fun p -> expr body.Site p.Type (Form.Local(p.Local, [])))
                    let own =
                        match Map.tryFind definition.Name predicateOwners with
                        | Some(c, true) -> [ c ]
                        | _ -> byFunction |> Map.tryFind definition.Name |> Option.defaultValue []
                    let premises = own |> List.map (fun c -> call body.Site c.Requires (requireArgs c rootArgs))
                    let rec uses (item: Expr) : (Contract * Site * Parameter list * Expr) list =
                        let all items = List.collect uses items
                        let wrap transform obligations = obligations |> List.map (fun (c, site, ps, check) -> c, site, ps, transform check)
                        let target head arguments =
                            match head.Form with
                            | Form.Global(name, _) when byFunction.ContainsKey name ->
                                [ for contract in byFunction[name] do
                                    let kinds = fst (arrows contract.Requires.Type)
                                    let supplied = arguments |> List.truncate kinds.Length
                                    let rest = kinds |> List.skip supplied.Length |> List.mapi (fun i kind -> { Local = fresh (); Name = $"remaining{i + 1}"; Type = kind })
                                    let values = supplied @ (rest |> List.map (fun p -> expr item.Site p.Type (Form.Local(p.Local, []))))
                                    yield contract, item.Site, rest, call item.Site contract.Requires values ]
                            | Form.Global _ -> []
                            | _ -> uses head
                        match item.Form with
                        | Form.Global _ -> target item []
                        | Form.Apply(head, args) ->
                            let rec flatten (head: Expr) args = match head.Form with Form.Apply(h, before) -> flatten h (before @ args) | _ -> head, args
                            let head, args = flatten head args
                            target head args @ all args
                        | Form.Lambda(ps, body) -> uses body |> List.map (fun (c, site, more, check) -> c, site, ps @ more, check)
                        | Form.If(condition, yes, no) ->
                            uses condition @ (uses yes |> wrap (guarded item.Site condition)) @ (uses no |> wrap (fun check -> expr item.Site ChecksInput.boolType (Form.If(condition, truth item.Site, check))))
                        | Form.Let(group, body) ->
                            (uses body @ all (group.Bindings |> List.map _.Body)) |> wrap (fun check -> expr item.Site ChecksInput.boolType (Form.Let(group, check)))
                        | Form.Match(subject, tree, branches) ->
                            let branchUses =
                                [ for i in 0 .. branches.Length - 1 do
                                    yield! uses branches[i].Body |> wrap (fun check ->
                                        let checkedBranches = branches |> List.mapi (fun j branch -> { branch with Body = if i = j then check else truth item.Site })
                                        expr item.Site ChecksInput.boolType (Form.Match(subject, tree, checkedBranches))) ]
                            uses subject @ branchUses
                        | Form.Tuple items | Form.List items -> all items
                        | Form.Record fields -> all (List.map snd fields)
                        | Form.Update(value, fields) -> all (value :: List.map snd fields)
                        | Form.Part(value, _) | Form.Negate value -> uses value
                        | _ -> []
                    for index, (contract, site, extra, check) in uses body |> List.indexed do
                        let name = { Module = owner.Id; Name = definition.Name.Name + "/requires/" + contract.Declaration.Name.Name + "@" + string index }
                        let check = guarded site (conjunction site premises) check
                        // The outer site deliberately points at the call, not the caller's declaration.
                        emit true { Name = name; Quantified = definition.Quantified; Body = lambda site (parameters @ extra) check }
                        depends <- depends.Add(name, Set.ofList [ definition.Name; contract.Function.Name ])
    { Modules = made; Forced = forced; Contracts = contracts; Problems = List.ofSeq problems; Consistency = consistency; Safety = safety; Depends = depends; Premises = premises }
