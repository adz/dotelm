/// Proof-only predicates become ordinary Boolean core obligations, never executable program definitions.
module internal Termacy.Elm.Compiler.ChecksContracts

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

let private arrows = Arrows.split

let rec references (item: Expr) : Set<GlobalName> =
    match item.Form with
    | Form.Global(name, _) -> Set.singleton name
    | _ -> Exprs.children item.Form |> List.map references |> Set.unionMany

let hasContracts (modules: Map<ModuleId, Module>) =
    modules |> Map.exists (fun _ owner -> not owner.Conditions.IsEmpty)

type Contract =
    { Declaration: Definition
      Function: Definition
      Requires: Expr
      Ensures: Expr
      Preconditions: Condition list }

type Prepared =
    { Modules: Map<ModuleId, Module>
      Forced: Set<GlobalName>
      Contracts: Contract list
      Problems: ChecksRules.Problem list
      Consistency: Map<GlobalName, GlobalName>
      Safety: Map<GlobalName, GlobalName>
      Depends: Map<GlobalName, Set<GlobalName>>
      Premises: Map<GlobalName, Expr>
      Locations: Map<GlobalName, Condition list> }

let prepare (modules: Map<ModuleId, Module>) =
    let definitions =
        modules
        |> Map.values
        |> Seq.collect Definitions.ofModule
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq

    let contracts = ResizeArray<Contract>()
    let problems = ResizeArray<ChecksRules.Problem>()
    let mutable made = modules
    let mutable forced = Set.empty
    let mutable consistency = Map.empty
    let mutable safety = Map.empty
    let mutable depends = Map.empty
    let mutable premises = Map.empty
    let mutable locations = Map.empty
    let mutable next = 2000000

    let fresh () =
        next <- next + 1
        next

    let expr site kind form : Expr =
        { Type = kind
          Site = site
          Form = form }

    let call site (head: Expr) args =
        let head = { head with Site = site }

        let result =
            (head.Type, args)
            ||> List.fold (fun kind _ ->
                match kind with
                | Type.Function(_, rest) -> rest
                | _ -> kind)

        if args.IsEmpty then
            head
        else
            expr site result (Form.Apply(head, args))

    let truth site =
        expr site ChecksInput.boolType (Form.Constant(Constant.Bool true))

    let guarded site condition body =
        expr site ChecksInput.boolType (Form.If(condition, body, truth site))

    let conjunction site conditions =
        List.foldBack
            (fun condition rest ->
                expr
                    site
                    ChecksInput.boolType
                    (Form.If(condition, rest, expr site ChecksInput.boolType (Form.Constant(Constant.Bool false)))))
            conditions
            (truth site)

    let emit forcedProperty (definition: Definition) =
        let owner = made[definition.Name.Module]

        made <-
            made.Add(
                owner.Id,
                { owner with
                    Definitions = owner.Definitions @ [ false, [ definition ] ]
                    Exports =
                        if forcedProperty then
                            owner.Exports.Add definition.Name.Name
                        else
                            owner.Exports }
            )

        if forcedProperty then
            forced <- forced.Add definition.Name

    let lambda site parameters body =
        if List.isEmpty parameters then
            body
        else
            expr
                site
                (Arrows.make (List.map (fun (p: Parameter) -> p.Type) parameters) body.Type)
                (Form.Lambda(parameters, body))

    for KeyValue(_, owner) in modules do
        for target, conditions in owner.Conditions |> List.groupBy _.Function do
            let definition = definitions[target]

            let preconditions =
                conditions |> List.filter (fun condition -> condition.Kind = Requires)

            let postconditions =
                conditions |> List.filter (fun condition -> condition.Kind = Ensures)

            let site = conditions.Head.Predicate.Site

            let argumentTypes =
                match preconditions, postconditions with
                | first :: _, _ -> fst (arrows first.Predicate.Type)
                | [], first :: _ -> fst (arrows first.Predicate.Type) |> List.rev |> List.tail |> List.rev
                | _ -> []

            let parameters =
                argumentTypes
                |> List.mapi (fun index kind ->
                    { Local = fresh ()
                      Name = $"argument{index + 1}"
                      Type = kind })

            let arguments =
                parameters
                |> List.map (fun parameter -> expr site parameter.Type (Form.Local(parameter.Local, [])))

            let requires =
                preconditions
                |> List.map (fun condition -> call condition.Predicate.Site condition.Predicate arguments)
                |> conjunction site
                |> lambda site parameters

            let postconditions =
                if not postconditions.IsEmpty then
                    postconditions
                    |> List.map (fun condition -> "ensures" + string condition.Number, condition.Predicate)
                else
                    let resultType =
                        (definition.Body.Type, parameters)
                        ||> List.fold (fun kind _ ->
                            match kind with
                            | Type.Function(_, rest) -> rest
                            | _ -> kind)

                    let result =
                        { Local = fresh ()
                          Name = "result"
                          Type = resultType }

                    [ "$entry", lambda site (parameters @ [ result ]) (truth site) ]

            for name, ensures in postconditions do
                let declaration =
                    { Name =
                        { target with
                            Name = target.Name + "/" + name }
                      Quantified = definition.Quantified
                      Body = ensures }

                contracts.Add
                    { Declaration = declaration
                      Function = definition
                      Requires = requires
                      Ensures = ensures
                      Preconditions = preconditions }

    let mutable requiredPredicates = Map.empty

    let contracts =
        contracts
        |> Seq.map (fun contract ->
            let predicate label body =
                let name =
                    { contract.Declaration.Name with
                        Name = "$" + label + "/" + contract.Declaration.Name.Name }

                emit
                    false
                    { Name = name
                      Quantified = contract.Function.Quantified
                      Body = body }

                expr
                    body.Site
                    body.Type
                    (Form.Global(
                        name,
                        contract.Function.Quantified
                        |> List.map (fun variable -> Type.Variable variable.Id)
                    ))

            let requires =
                match Map.tryFind contract.Function.Name requiredPredicates with
                | Some predicate -> predicate
                | None ->
                    let requires = predicate "requires" contract.Requires
                    requiredPredicates <- requiredPredicates.Add(contract.Function.Name, requires)
                    requires

            { contract with
                Requires = requires
                Ensures = predicate "ensures" contract.Ensures })
        |> Seq.toList

    let byFunction = contracts |> List.groupBy (fun c -> c.Function.Name) |> Map.ofList

    let requireArgs (contract: Contract) args =
        args |> List.truncate (fst (arrows contract.Requires.Type)).Length

    for contract in contracts do
        let declaration = contract.Declaration
        let home = declaration.Name.Module
        let site = declaration.Body.Site

        let parameters =
            fst (arrows contract.Requires.Type)
            |> List.mapi (fun i kind ->
                { Local = fresh ()
                  Name = $"arg{i + 1}"
                  Type = kind })

        let args =
            parameters |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))

        let requires =
            byFunction[contract.Function.Name]
            |> List.map (fun c -> call site c.Requires (requireArgs c args))
            |> conjunction site

        let actual =
            call
                site
                (expr
                    site
                    contract.Function.Body.Type
                    (Form.Global(
                        contract.Function.Name,
                        contract.Function.Quantified
                        |> List.map (fun variable -> Type.Variable variable.Id)
                    )))
                (requireArgs contract args)
        // Binding the result retains evaluation even when the postcondition ignores it.
        let result =
            { Local = fresh ()
              Name = "result"
              Quantified = []
              Body = actual }

        let ensures =
            call
                site
                contract.Ensures
                (requireArgs contract args
                 @ [ expr site actual.Type (Form.Local(result.Local, [])) ])

        let check =
            expr
                site
                ChecksInput.boolType
                (Form.Let(
                    { Recursive = false
                      Bindings = [ result ] },
                    ensures
                ))

        let guarded = guarded site requires check
        let name = declaration.Name

        let definition =
            { Name = name
              Quantified = contract.Function.Quantified
              Body = lambda site parameters guarded }

        emit true definition
        depends <- depends.Add(name, Set.singleton contract.Function.Name)
        // No preconditions means there is nothing that can fault, so a safety obligation
        // would only repeat whatever stopped the postcondition itself.
        if not contract.Preconditions.IsEmpty then
            let safeName =
                { declaration.Name with
                    Name = "$requiresSafe/" + declaration.Name.Name }

            let predicate = call site contract.Requires (requireArgs contract args)

            let evaluated =
                { Local = fresh ()
                  Name = "condition"
                  Quantified = []
                  Body = predicate }

            emit
                true
                { Name = safeName
                  Quantified = contract.Function.Quantified
                  Body =
                    lambda
                        site
                        parameters
                        (expr
                            site
                            ChecksInput.boolType
                            (Form.Let(
                                { Recursive = false
                                  Bindings = [ evaluated ] },
                                truth site
                            ))) }

            safety <- safety.Add(safeName, contract.Function.Name)

    for KeyValue(target, cs) in byFunction do
        let first = cs.Head
        let site = first.Declaration.Body.Site

        let parameters =
            fst (arrows first.Requires.Type)
            |> List.mapi (fun i kind ->
                { Local = fresh ()
                  Name = $"arg{i + 1}"
                  Type = kind })

        let args =
            parameters |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))

        let premise =
            cs
            |> List.map (fun c -> call site c.Requires (requireArgs c args))
            |> conjunction site

        let name =
            { first.Declaration.Name with
                Name = "$requiresInhabited/" + first.Declaration.Name.Name }

        let negated =
            expr
                site
                ChecksInput.boolType
                (Form.If(premise, expr site ChecksInput.boolType (Form.Constant(Constant.Bool false)), truth site))

        emit
            true
            { Name = name
              Quantified = first.Function.Quantified
              Body = lambda site parameters negated }

        consistency <- consistency.Add(name, target)

        let premiseName =
            { target with
                Name = "$requiresAll/" + target.Name }

        let targetSite = first.Function.Body.Site
        let targetArgs = args |> List.map (fun arg -> { arg with Site = targetSite })

        let targetPremise =
            cs
            |> List.map (fun c -> call targetSite { c.Requires with Site = targetSite } (requireArgs c targetArgs))
            |> conjunction targetSite

        let body = lambda targetSite parameters targetPremise

        emit
            false
            { Name = premiseName
              Quantified = first.Function.Quantified
              Body = body }

        premises <-
            premises.Add(
                target,
                expr
                    targetSite
                    body.Type
                    (Form.Global(
                        premiseName,
                        first.Function.Quantified
                        |> List.map (fun variable -> Type.Variable variable.Id)
                    ))
            )
    // Each syntactic use gets a path-sensitive obligation. A function escaping as a value is
    // checked for every remaining argument rather than silently trusting a later application.
    let predicateOwners =
        contracts
        |> List.collect (fun c ->
            [ match c.Requires.Form with
              | Form.Global(name, _) -> yield name, (c, false)
              | _ -> ()
              match c.Ensures.Form with
              | Form.Global(name, _) -> yield name, (c, true)
              | _ -> () ])
        |> Map.ofList

    let inspected =
        modules
        |> Map.map (fun id owner ->
            let predicates =
                Definitions.ofModule made[id]
                |> List.filter (fun d -> predicateOwners.ContainsKey d.Name)

            { owner with
                Definitions = owner.Definitions @ [ false, predicates ] })

    let pendingCalls =
        ResizeArray<GlobalName * Definition * Parameter list * Expr * Contract * Site>()

    for KeyValue(_, owner) in inspected do
        for _, members in owner.Definitions do
            for definition in members do
                if not (contracts |> List.exists (fun c -> c.Declaration.Name = definition.Name)) then
                    let parameters, body =
                        match definition.Body.Form with
                        | Form.Lambda(ps, body) -> ps, body
                        | _ -> [], definition.Body

                    let remaining =
                        fst (arrows body.Type)
                        |> List.mapi (fun i kind ->
                            { Local = fresh ()
                              Name = $"arg{parameters.Length + i + 1}"
                              Type = kind })

                    let body =
                        if remaining.IsEmpty then
                            body
                        else
                            call
                                body.Site
                                body
                                (remaining |> List.map (fun p -> expr body.Site p.Type (Form.Local(p.Local, []))))

                    let parameters = parameters @ remaining

                    let rootArgs =
                        parameters
                        |> List.map (fun p -> expr body.Site p.Type (Form.Local(p.Local, [])))

                    let own =
                        match Map.tryFind definition.Name predicateOwners with
                        | Some(c, true) -> [ c ]
                        | _ -> byFunction |> Map.tryFind definition.Name |> Option.defaultValue []

                    let premises =
                        own |> List.map (fun c -> call body.Site c.Requires (requireArgs c rootArgs))

                    let rec uses (item: Expr) : (Contract * Site * Parameter list * Expr) list =
                        let all items = List.collect uses items

                        let wrap transform obligations =
                            obligations
                            |> List.map (fun (c, site, ps, check) -> c, site, ps, transform check)

                        let target head arguments =
                            match head.Form with
                            | Form.Global(name, given) when byFunction.ContainsKey name ->
                                [ for contract in
                                      byFunction[name]
                                      |> List.truncate 1
                                      |> List.filter (fun contract -> not contract.Preconditions.IsEmpty) do
                                      let contract =
                                          if given.IsEmpty then
                                              contract
                                          else
                                              let instantiate = Types.instantiate contract.Function.Quantified given

                                              let form =
                                                  match contract.Requires.Form with
                                                  | Form.Global(predicate, arguments) ->
                                                      Form.Global(predicate, List.map instantiate arguments)
                                                  | form -> form

                                              { contract with
                                                  Requires =
                                                      { contract.Requires with
                                                          Type = instantiate contract.Requires.Type
                                                          Form = form } }

                                      let kinds = fst (arrows contract.Requires.Type)
                                      let supplied = arguments |> List.truncate kinds.Length

                                      let rest =
                                          kinds
                                          |> List.skip supplied.Length
                                          |> List.mapi (fun i kind ->
                                              { Local = fresh ()
                                                Name = $"remaining{i + 1}"
                                                Type = kind })

                                      let values =
                                          supplied
                                          @ (rest |> List.map (fun p -> expr item.Site p.Type (Form.Local(p.Local, []))))

                                      yield contract, item.Site, rest, call item.Site contract.Requires values ]
                            | Form.Global _ -> []
                            | _ -> uses head

                        match item.Form with
                        | Form.Global _ -> target item []
                        | Form.Apply(head, args) ->
                            let rec flatten (head: Expr) args =
                                match head.Form with
                                | Form.Apply(h, before) -> flatten h (before @ args)
                                | _ -> head, args

                            let head, args = flatten head args
                            target head args @ all args
                        | Form.Lambda(ps, body) ->
                            uses body |> List.map (fun (c, site, more, check) -> c, site, ps @ more, check)
                        | Form.If(condition, yes, no) ->
                            uses condition
                            @ (uses yes |> wrap (guarded item.Site condition))
                            @ (uses no
                               |> wrap (fun check ->
                                   expr item.Site ChecksInput.boolType (Form.If(condition, truth item.Site, check))))
                        | Form.Let(group, body) ->
                            (uses body @ all (group.Bindings |> List.map _.Body))
                            |> wrap (fun check -> expr item.Site ChecksInput.boolType (Form.Let(group, check)))
                        | Form.Match(subject, tree, branches) ->
                            let branchUses =
                                [ for i in 0 .. branches.Length - 1 do
                                      yield!
                                          uses branches[i].Body
                                          |> wrap (fun check ->
                                              let checkedBranches =
                                                  branches
                                                  |> List.mapi (fun j branch ->
                                                      { branch with
                                                          Body = if i = j then check else truth item.Site })

                                              expr
                                                  item.Site
                                                  ChecksInput.boolType
                                                  (Form.Match(subject, tree, checkedBranches))) ]

                            uses subject @ branchUses
                        | _ -> all (Exprs.children item.Form)

                    let caller =
                        match Map.tryFind definition.Name predicateOwners with
                        | Some(contract, _) -> contract.Function.Name
                        | None -> definition.Name

                    for contract, site, extra, check in uses body do
                        let check = guarded site (conjunction site premises) check
                        pendingCalls.Add(caller, definition, parameters @ extra, check, contract, site)

    for caller, calls in pendingCalls |> Seq.groupBy (fun (caller, _, _, _, _, _) -> caller) do
        let owner = modules[caller.Module]

        let ordered =
            calls
            |> Seq.sortBy (fun (_, _, _, _, _, site) -> owner.Sites[site].Start.Offset, owner.Sites[site].End.Offset)

        for index, (_, definition, parameters, check, contract, site) in ordered |> Seq.indexed do
            let target =
                String.concat "." (contract.Function.Name.Module.Name @ [ contract.Function.Name.Name ])

            let name =
                { caller with
                    Name = caller.Name + "/requires" + string (index + 1) + " of " + target }

            emit
                true
                { Name = name
                  Quantified = definition.Quantified
                  Body = lambda site parameters check }

            locations <- locations.Add(name, contract.Preconditions)
            depends <- depends.Add(name, Set.ofList [ caller; contract.Function.Name ])

    { Modules = made
      Forced = forced
      Contracts = contracts
      Problems = List.ofSeq problems
      Consistency = consistency
      Safety = safety
      Depends = depends
      Premises = premises
      Locations = locations }
