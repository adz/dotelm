/// Proof-only predicates become ordinary Boolean core obligations, never executable program definitions.
module internal Termacy.Elm.Compiler.ChecksContracts

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

let private arrows = Arrows.split

let rec references (item: Expr) : Set<GlobalName> =
    match item.Form with
    | Form.Global(name, _) -> Set.singleton name
    | _ -> Exprs.children item.Form |> List.map references |> Set.unionMany

let hasContracts (modules: Map<ModuleId, Module>) = modules |> Map.exists (fun _ owner -> not owner.Conditions.IsEmpty)

type Contract = {
    Declaration: Definition
    Function: Definition
    Requires: Expr
    Ensures: Expr
    Preconditions: Condition list
}
type Prepared = {
    Modules: Map<ModuleId, Module>
    Forced: Set<GlobalName>
    Contracts: Contract list
    Problems: ChecksRules.Problem list
    Consistency: Map<GlobalName, GlobalName>
    Safety: Map<GlobalName, GlobalName>
    Depends: Map<GlobalName, Set<GlobalName>>
    Premises: Map<GlobalName, Expr>
    Locations: Map<GlobalName, Condition list>
}

type private CallUse = { Contract: Contract; Site: Site; Parameters: Parameter list; Check: Expr }
type private CallObligation = { Caller: GlobalName; Definition: Definition; Use: CallUse }

let private expression site kind form : Expr = { Type = kind; Site = site; Form = form }
let private truth site = expression site ChecksInput.boolType (Form.Constant(Constant.Bool true))
let private guarded site condition body = expression site ChecksInput.boolType (Form.If(condition, body, truth site))
let private conjunction site conditions =
    List.foldBack
        (fun condition rest ->
            expression
                site
                ChecksInput.boolType
                (Form.If(condition, rest, expression site ChecksInput.boolType (Form.Constant(Constant.Bool false)))))
        conditions
        (truth site)

let private call site (head: Expr) arguments =
    let head = { head with Site = site }
    let result =
        (head.Type, arguments)
        ||> List.fold (fun kind _ ->
            match kind with
            | Type.Function(_, rest) -> rest
            | _ -> kind)
    if arguments.IsEmpty then head else expression site result (Form.Apply(head, arguments))

let private lambda site parameters body =
    if List.isEmpty parameters then
        body
    else
        expression
            site
            (Arrows.make (List.map (fun (parameter: Parameter) -> parameter.Type) parameters) body.Type)
            (Form.Lambda(parameters, body))

let private parametersFor freshLocal kinds =
    kinds |> List.mapi (fun index kind -> { Local = freshLocal (); Name = $"arg{index + 1}"; Type = kind })
let private argumentsFor site parameters =
    parameters
    |> List.map (fun (parameter: Parameter) -> expression site parameter.Type (Form.Local(parameter.Local, [])))
let private requiredArguments (contract: Contract) arguments =
    arguments |> List.truncate (fst (arrows contract.Requires.Type)).Length
let private quantifiedArguments (definition: Definition) =
    definition.Quantified |> List.map (fun variable -> Type.Variable variable.Id)

let private emit isProperty (definition: Definition) prepared =
    let owner = prepared.Modules[definition.Name.Module]
    let owner = {
        owner with
            Definitions = owner.Definitions @ [ false, [ definition ] ]
            Exports = if isProperty then owner.Exports.Add definition.Name.Name else owner.Exports
    }
    {
        prepared with
            Modules = prepared.Modules.Add(owner.Id, owner)
            Forced = if isProperty then prepared.Forced.Add definition.Name else prepared.Forced
    }

let private contractsFor freshLocal (definition: Definition) conditions =
    let preconditions = conditions |> List.filter (fun condition -> condition.Kind = Requires)
    let postconditions = conditions |> List.filter (fun condition -> condition.Kind = Ensures)
    let site = conditions.Head.Predicate.Site
    let argumentTypes =
        match preconditions, postconditions with
        | first :: _, _ -> fst (arrows first.Predicate.Type)
        | [], first :: _ -> fst (arrows first.Predicate.Type) |> List.rev |> List.tail |> List.rev
        | _ -> []
    let parameters =
        argumentTypes
        |> List.mapi (fun index kind -> { Local = freshLocal (); Name = $"argument{index + 1}"; Type = kind })
    let arguments = argumentsFor site parameters
    let requires =
        preconditions
        |> List.map (fun condition -> call condition.Predicate.Site condition.Predicate arguments)
        |> conjunction site
        |> lambda site parameters
    let postconditions =
        if not postconditions.IsEmpty then
            postconditions |> List.map (fun condition -> "ensures" + string condition.Number, condition.Predicate)
        else
            let resultType =
                (definition.Body.Type, parameters)
                ||> List.fold (fun kind _ ->
                    match kind with
                    | Type.Function(_, rest) -> rest
                    | _ -> kind)
            let result = { Local = freshLocal (); Name = "result"; Type = resultType }
            [ "$entry", lambda site (parameters @ [ result ]) (truth site) ]
    postconditions
    |> List.map (fun (name, ensures) -> {
        Declaration = {
            Name = { definition.Name with Name = definition.Name.Name + "/" + name }
            Quantified = definition.Quantified
            Body = ensures
        }
        Function = definition
        Requires = requires
        Ensures = ensures
        Preconditions = preconditions
    })

let private definePredicate label (contract: Contract) body prepared =
    let name = { contract.Declaration.Name with Name = "$" + label + "/" + contract.Declaration.Name.Name }
    let prepared = emit false { Name = name; Quantified = contract.Function.Quantified; Body = body } prepared
    expression body.Site body.Type (Form.Global(name, quantifiedArguments contract.Function)), prepared

let private definePredicates contracts prepared =
    let define (prepared, requiredPredicates, defined) contract =
        let requires, prepared, requiredPredicates =
            match Map.tryFind contract.Function.Name requiredPredicates with
            | Some predicate -> predicate, prepared, requiredPredicates
            | None ->
                let requires, prepared = definePredicate "requires" contract contract.Requires prepared
                requires, prepared, requiredPredicates.Add(contract.Function.Name, requires)
        let ensures, prepared = definePredicate "ensures" contract contract.Ensures prepared
        prepared, requiredPredicates, { contract with Requires = requires; Ensures = ensures } :: defined
    let prepared, _, defined = List.fold define (prepared, Map.empty, []) contracts
    { prepared with Contracts = List.rev defined }

let private emitSafety freshLocal parameters arguments (contract: Contract) prepared =
    // No preconditions means there is nothing that can fault, even for inputs we cannot generate.
    if contract.Preconditions.IsEmpty then
        prepared
    else
        let site = contract.Declaration.Body.Site
        let name = { contract.Declaration.Name with Name = "$requiresSafe/" + contract.Declaration.Name.Name }
        let predicate = call site contract.Requires (requiredArguments contract arguments)
        let evaluated = { Local = freshLocal (); Name = "condition"; Quantified = []; Body = predicate }
        let body =
            expression site ChecksInput.boolType (Form.Let({ Recursive = false; Bindings = [ evaluated ] }, truth site))
        let prepared =
            emit
                true
                { Name = name; Quantified = contract.Function.Quantified; Body = lambda site parameters body }
                prepared
        { prepared with Safety = prepared.Safety.Add(name, contract.Function.Name) }

let private emitPostcondition freshLocal byFunction prepared (contract: Contract) =
    let site = contract.Declaration.Body.Site
    let parameters = parametersFor freshLocal (fst (arrows contract.Requires.Type))
    let arguments = argumentsFor site parameters
    let requires =
        byFunction
        |> Map.find contract.Function.Name
        |> List.map (fun contract -> call site contract.Requires (requiredArguments contract arguments))
        |> conjunction site
    let actual =
        call
            site
            (expression
                site
                contract.Function.Body.Type
                (Form.Global(contract.Function.Name, quantifiedArguments contract.Function)))
            (requiredArguments contract arguments)
    // Binding the result retains evaluation even when the postcondition ignores it.
    let result = { Local = freshLocal (); Name = "result"; Quantified = []; Body = actual }
    let ensures =
        call
            site
            contract.Ensures
            (requiredArguments contract arguments @ [ expression site actual.Type (Form.Local(result.Local, [])) ])
    let check = expression site ChecksInput.boolType (Form.Let({ Recursive = false; Bindings = [ result ] }, ensures))
    let definition = {
        Name = contract.Declaration.Name
        Quantified = contract.Function.Quantified
        Body = lambda site parameters (guarded site requires check)
    }
    let prepared = emit true definition prepared
    let prepared = {
        prepared with
            Depends = prepared.Depends.Add(definition.Name, Set.singleton contract.Function.Name)
    }
    emitSafety freshLocal parameters arguments contract prepared

let private emitEntryPremise freshLocal prepared (target, contracts: Contract list) =
    let first = contracts.Head
    let site = first.Declaration.Body.Site
    let parameters = parametersFor freshLocal (fst (arrows first.Requires.Type))
    let arguments = argumentsFor site parameters
    let premise =
        contracts
        |> List.map (fun contract -> call site contract.Requires (requiredArguments contract arguments))
        |> conjunction site
    let name = { first.Declaration.Name with Name = "$requiresInhabited/" + first.Declaration.Name.Name }
    let negated =
        expression
            site
            ChecksInput.boolType
            (Form.If(premise, expression site ChecksInput.boolType (Form.Constant(Constant.Bool false)), truth site))
    // An empty conjunction is inhabited for every argument type, even those we cannot generate.
    let prepared =
        if first.Preconditions.IsEmpty then
            prepared
        else
            let prepared =
                emit
                    true
                    { Name = name; Quantified = first.Function.Quantified; Body = lambda site parameters negated }
                    prepared
            { prepared with Consistency = prepared.Consistency.Add(name, target) }
    let premiseName = { target with Name = "$requiresAll/" + target.Name }
    let targetSite = first.Function.Body.Site
    let targetArguments = arguments |> List.map (fun argument -> { argument with Site = targetSite })
    let targetPremise =
        contracts
        |> List.map (fun contract ->
            call targetSite { contract.Requires with Site = targetSite } (requiredArguments contract targetArguments))
        |> conjunction targetSite
    let body = lambda targetSite parameters targetPremise
    let prepared = emit false { Name = premiseName; Quantified = first.Function.Quantified; Body = body } prepared
    let premise = expression targetSite body.Type (Form.Global(premiseName, quantifiedArguments first.Function))
    { prepared with Premises = prepared.Premises.Add(target, premise) }

let private instantiateRequires given (contract: Contract) =
    if List.isEmpty given then
        contract
    else
        let instantiate = Types.instantiate contract.Function.Quantified given
        let form =
            match contract.Requires.Form with
            | Form.Global(predicate, arguments) -> Form.Global(predicate, List.map instantiate arguments)
            | form -> form
        { contract with Requires = { contract.Requires with Type = instantiate contract.Requires.Type; Form = form } }

let private requiredCalls freshLocal site contracts given arguments =
    let contracts = contracts |> List.truncate 1 |> List.filter (fun contract -> not contract.Preconditions.IsEmpty)
    [
        for contract in contracts do
            let contract = instantiateRequires given contract
            let kinds = fst (arrows contract.Requires.Type)
            let supplied = arguments |> List.truncate kinds.Length
            let remaining =
                kinds
                |> List.skip supplied.Length
                |> List.mapi (fun index kind -> { Local = freshLocal (); Name = $"remaining{index + 1}"; Type = kind })
            let values = supplied @ argumentsFor site remaining
            let check = call site contract.Requires values
            yield { Contract = contract; Site = site; Parameters = remaining; Check = check }
    ]

let private transformUses transform obligations =
    obligations |> List.map (fun obligation -> { obligation with Check = transform obligation.Check })

let private matchUses collectUses (item: Expr) subject tree (branches: Branch list) =
    let branchUses = [
        for index in 0 .. List.length branches - 1 do
            yield!
                collectUses branches[index].Body
                |> transformUses (fun check ->
                    let checkedBranches =
                        branches
                        |> List.mapi (fun branchIndex branch -> {
                            branch with
                                Body = if index = branchIndex then check else truth item.Site
                        })
                    expression item.Site ChecksInput.boolType (Form.Match(subject, tree, checkedBranches)))
    ]
    collectUses subject @ branchUses

let rec private flattenApplication (head: Expr) arguments =
    match head.Form with
    | Form.Apply(inner, before) -> flattenApplication inner (before @ arguments)
    | _ -> head, arguments

let rec private collectUses freshLocal byFunction (item: Expr) : CallUse list =
    let collect = collectUses freshLocal byFunction
    let all items = List.collect collect items
    let target (head: Expr) arguments =
        match head.Form with
        | Form.Global(name, given) when Map.containsKey name byFunction ->
            requiredCalls freshLocal item.Site byFunction[name] given arguments
        | Form.Global _ -> []
        | _ -> collect head
    match item.Form with
    | Form.Global _ -> target item []
    | Form.Apply(head, arguments) ->
        let head, arguments = flattenApplication head arguments
        target head arguments @ all arguments
    | Form.Lambda(parameters, body) ->
        collect body |> List.map (fun obligation -> { obligation with Parameters = parameters @ obligation.Parameters })
    | Form.If(condition, whenTrue, whenFalse) ->
        collect condition
        @ (collect whenTrue |> transformUses (guarded item.Site condition))
        @ (collect whenFalse
           |> transformUses (fun check ->
               expression item.Site ChecksInput.boolType (Form.If(condition, truth item.Site, check))))
    | Form.Let(group, body) ->
        (collect body @ all (group.Bindings |> List.map _.Body))
        |> transformUses (fun check -> expression item.Site ChecksInput.boolType (Form.Let(group, check)))
    | Form.Match(subject, tree, branches) -> matchUses collect item subject tree branches
    | _ -> all (Exprs.children item.Form)

let private predicateOwners contracts =
    contracts
    |> List.collect (fun contract -> [
        match contract.Requires.Form with
        | Form.Global(name, _) -> yield name, (contract, false)
        | _ -> ()
        match contract.Ensures.Form with
        | Form.Global(name, _) -> yield name, (contract, true)
        | _ -> ()
    ])
    |> Map.ofList

let private inspectDefinition freshLocal byFunction owners (definition: Definition) =
    let parameters, body =
        match definition.Body.Form with
        | Form.Lambda(parameters, body) -> parameters, body
        | _ -> [], definition.Body
    let remaining =
        fst (arrows body.Type)
        |> List.mapi (fun index kind -> {
            Local = freshLocal ()
            Name = $"arg{parameters.Length + index + 1}"
            Type = kind
        })
    let body = if remaining.IsEmpty then body else call body.Site body (argumentsFor body.Site remaining)
    let parameters = parameters @ remaining
    let rootArguments = argumentsFor body.Site parameters
    let own =
        match Map.tryFind definition.Name owners with
        | Some(contract, true) -> [ contract ]
        | _ -> byFunction |> Map.tryFind definition.Name |> Option.defaultValue []
    let premises =
        own |> List.map (fun contract -> call body.Site contract.Requires (requiredArguments contract rootArguments))
    let caller =
        match Map.tryFind definition.Name owners with
        | Some(contract, _) -> contract.Function.Name
        | None -> definition.Name
    [
        for obligation in collectUses freshLocal byFunction body do
            yield {
                Caller = caller
                Definition = definition
                Use = {
                    obligation with
                        Parameters = parameters @ obligation.Parameters
                        Check = guarded obligation.Site (conjunction obligation.Site premises) obligation.Check
                }
            }
    ]

let private findCalls freshLocal original prepared byFunction =
    let owners = predicateOwners prepared.Contracts
    let declarations = prepared.Contracts |> List.map _.Declaration.Name |> Set.ofList
    let inspected =
        original
        |> Map.map (fun moduleId owner ->
            let predicates =
                Definitions.ofModule prepared.Modules[moduleId]
                |> List.filter (fun definition -> owners.ContainsKey definition.Name)
            { owner with Definitions = owner.Definitions @ [ false, predicates ] })
    // Each syntactic use gets a path-sensitive obligation. An escaping function is checked
    // for every remaining argument rather than silently trusting a later application.
    [
        for KeyValue(_, owner) in inspected do
            for definition in Definitions.ofModule owner do
                if not (declarations.Contains definition.Name) then
                    yield! inspectDefinition freshLocal byFunction owners definition
    ]

let private emitCalls original prepared calls =
    let emitCaller prepared (caller: GlobalName, calls) =
        let owner = Map.find caller.Module original
        let ordered =
            calls
            |> Seq.sortBy (fun obligation ->
                let range = owner.Sites[obligation.Use.Site]
                range.Start.Offset, range.End.Offset)
        (prepared, ordered |> Seq.indexed)
        ||> Seq.fold (fun prepared (index, obligation) ->
            let usage = obligation.Use
            let target =
                String.concat "." (usage.Contract.Function.Name.Module.Name @ [ usage.Contract.Function.Name.Name ])
            let name = { caller with Name = caller.Name + "/requires" + string (index + 1) + " of " + target }
            let definition = {
                Name = name
                Quantified = obligation.Definition.Quantified
                Body = lambda usage.Site usage.Parameters usage.Check
            }
            let prepared = emit true definition prepared
            {
                prepared with
                    Locations = prepared.Locations.Add(name, usage.Contract.Preconditions)
                    Depends = prepared.Depends.Add(name, Set.ofList [ caller; usage.Contract.Function.Name ])
            })
    calls |> Seq.groupBy _.Caller |> Seq.fold emitCaller prepared

let prepare (modules: Map<ModuleId, Module>) =
    let definitions =
        modules
        |> Map.values
        |> Seq.collect Definitions.ofModule
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq
    // Proof-generated locals occupy a separate range from locals lowered from source.
    let firstProofLocal = 2000000
    let mutable nextLocal = firstProofLocal
    let freshLocal () =
        nextLocal <- nextLocal + 1
        nextLocal
    let contracts = [
        for KeyValue(_, owner) in modules do
            for target, conditions in owner.Conditions |> List.groupBy _.Function do
                yield! contractsFor freshLocal definitions[target] conditions
    ]
    let prepared =
        {
            Modules = modules
            Forced = Set.empty
            Contracts = []
            Problems = []
            Consistency = Map.empty
            Safety = Map.empty
            Depends = Map.empty
            Premises = Map.empty
            Locations = Map.empty
        }
        |> definePredicates contracts
    let byFunction = prepared.Contracts |> List.groupBy (fun contract -> contract.Function.Name) |> Map.ofList
    let prepared = prepared.Contracts |> List.fold (emitPostcondition freshLocal byFunction) prepared
    let prepared = byFunction |> Map.toList |> List.fold (emitEntryPremise freshLocal) prepared
    let calls = findCalls freshLocal modules prepared byFunction
    emitCalls modules prepared calls
