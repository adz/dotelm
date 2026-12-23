/// Turns proof conditions and type invariants into runtime faults, for replay only.
module DotElm.Compiler.Watched

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

type private Context = {
    Modules: Map<ModuleId, Module>
    Invariants: Map<GlobalName, (Module * Invariant) list>
    InvariantNames: Set<GlobalName>
    mutable NextLocal: int
}

type private Check = {
    Condition: Expr
    Kind: string
    Text: string
    Range: SourceRange
    SourcePath: string
    Result: Expr option
}

let private coreType (moduleName: string) (name: string) =
    Type.Named({ Module = { Package = Language.corePackage + "@1.0.5"; Name = [ moduleName ] }; Name = name }, [])

let private boolType = coreType "Basics" "Bool"
let private intType = coreType "Basics" "Int"
let private stringType = coreType "String" "String"

let private emptyRange = { Start = { Offset = 0; Line = 1; Column = 1 }; End = { Offset = 0; Line = 1; Column = 1 } }

let private pack (range: SourceRange) =
    let column value = int64 (min value 0xfff)
    (int64 range.Start.Line <<< 44)
    ||| (column range.Start.Column <<< 32)
    ||| (int64 range.End.Line <<< 12)
    ||| column range.End.Column

let rec private afterArrows count kind =
    if count <= 0 then
        kind
    else
        match kind with
        | Type.Function(_, result) -> afterArrows (count - 1) result
        | _ -> kind

let private freshLocal (context: Context) =
    context.NextLocal <- context.NextLocal + 1
    context.NextLocal

let private stringExpr (text: string) (site: int) = {
    Type = stringType
    Site = site
    Form = Form.Constant(Constant.String text)
}

let private intExpr (value: int64) (site: int) = {
    Type = intType
    Site = site
    Form = Form.Constant(Constant.Number(Integer(bigint value)))
}

let private localExpr (site: int) (parameter: Parameter) = {
    Type = parameter.Type
    Site = site
    Form = Form.Local(parameter.Local, [])
}

let private applyCondition (site: int) (predicate: Expr) (arguments: Expr list) =
    match arguments with
    | [] -> predicate
    | _ -> { Type = snd (Arrows.split predicate.Type); Site = site; Form = Form.Apply(predicate, arguments) }

let private faultExpr (moduleId: ModuleId) (functionName: string) (check: Check) (resultType: Type) (site: int) =
    let home = String.Join(".", moduleId.Name)
    let place = $"{check.SourcePath} {home}.{functionName}"
    let arguments = [
        stringExpr check.Kind site
        stringExpr check.Text site
        stringExpr place site
        intExpr (pack check.Range) site
    ]
    let view, arguments, externalType =
        match check.Result with
        | Some result ->
            let kind =
                Type.Function(
                    stringType,
                    Type.Function(
                        stringType,
                        Type.Function(stringType, Type.Function(intType, Type.Function(resultType, resultType)))
                    )
                )
            "Elm.Kernel.Watched.failWith", arguments @ [ result ], kind
        | None ->
            let kind =
                Type.Function(
                    stringType,
                    Type.Function(stringType, Type.Function(stringType, Type.Function(intType, resultType)))
                )
            "Elm.Kernel.Watched.fail", arguments, kind
    let head = { Type = externalType; Site = site; Form = Form.External(view, [ resultType ]) }
    { Type = resultType; Site = site; Form = Form.Apply(head, arguments) }

let private guard (moduleId: ModuleId) (functionName: string) (site: int) (checks: Check list) (body: Expr) =
    List.foldBack
        (fun check rest ->
            let fault = faultExpr moduleId functionName check rest.Type site
            { Type = rest.Type; Site = site; Form = Form.If(check.Condition, rest, fault) })
        checks
        body

let private targetName (invariant: Invariant) =
    match invariant.Target with
    | Type.Named(name, _) -> Some name
    | _ -> None

let rec private hasInvariant (invariants: Map<GlobalName, (Module * Invariant) list>) (kind: Type) =
    match kind with
    | Type.Named(name, _) -> invariants.ContainsKey name
    | Type.Record(fields, None) -> fields |> Map.exists (fun _ field -> hasInvariant invariants field)
    | Type.Tuple items -> items |> List.exists (hasInvariant invariants)
    | _ -> false

let private invariantRange (invariantModule: Module) (invariant: Invariant) =
    if invariant.Definition.Body.Site >= 0 && invariant.Definition.Body.Site < invariantModule.Sites.Length then
        invariantModule.Sites[invariant.Definition.Body.Site]
    else
        emptyRange

let rec private invariantChecks
    (context: Context)
    (moduleId: ModuleId)
    (functionName: string)
    (site: int)
    (value: Expr)
    =
    match value.Type with
    | Type.Named(name, arguments) ->
        match Map.tryFind name context.Invariants with
        | None -> []
        | Some invariants ->
            invariants
            |> List.map (fun (invariantModule, invariant) ->
                let typeArguments = if invariant.Definition.Quantified.IsEmpty then [] else arguments
                let predicate = {
                    Type = invariant.Definition.Body.Type
                    Site = site
                    Form = Form.Global(invariant.Definition.Name, typeArguments)
                }
                {
                    Condition = applyCondition site predicate [ value ]
                    Kind = "invariant"
                    Text = invariant.Text
                    Range = invariantRange invariantModule invariant
                    SourcePath = invariantModule.Path
                    Result = None
                })
    | Type.Record(fields, None) ->
        fields
        |> Map.toList
        |> List.collect (fun (field, kind) ->
            let part = { Type = kind; Site = site; Form = Form.Part(value, Step.Label field) }
            invariantChecks context moduleId functionName site part)
    | Type.Tuple items ->
        items
        |> List.mapi (fun index kind ->
            let part = { Type = kind; Site = site; Form = Form.Part(value, Step.Item index) }
            invariantChecks context moduleId functionName site part)
        |> List.concat
    | _ -> []

let private conditionChecks
    (sourcePath: string)
    (site: int)
    (parameters: Parameter list)
    (resultType: Type)
    (results: int option)
    (conditions: Condition list)
    =
    conditions
    |> List.map (fun condition ->
        let result =
            results |> Option.map (fun local -> { Type = resultType; Site = site; Form = Form.Local(local, []) })
        let arguments = parameters |> List.map (localExpr site) |> (fun items -> items @ Option.toList result)
        {
            Condition = applyCondition site condition.Predicate arguments
            Kind =
                match condition.Kind with
                | Requires -> "requires"
                | Ensures -> "ensures"
            Text = condition.Text
            Range = condition.Range
            SourcePath = sourcePath
            Result =
                match condition.Kind with
                | Ensures -> result
                | Requires -> None
        })

let rec private rewriteSelf (oldName: GlobalName) (newName: GlobalName) (expression: Expr) =
    let form =
        match expression.Form with
        | Form.Global(name, types) when name = oldName -> Form.Global(newName, types)
        | form -> Exprs.withChildren form (Exprs.children form |> List.map (rewriteSelf oldName newName))
    { expression with Form = form }

let private guardedBody
    (context: Context)
    (moduleId: ModuleId)
    (definition: Definition)
    (parameters: Parameter list)
    (resultType: Type)
    (requires: Condition list)
    (ensures: Condition list)
    (resultLocal: int)
    (resultValue: Expr)
    (site: int)
    compute
    =
    let module' = context.Modules[moduleId]
    let pre =
        conditionChecks module'.Path site parameters resultType None requires
        @ (parameters
           |> List.collect (fun parameter ->
               invariantChecks context moduleId definition.Name.Name site (localExpr site parameter)))
    let post =
        conditionChecks module'.Path site parameters resultType (Some resultLocal) ensures
        @ invariantChecks context moduleId definition.Name.Name site resultValue
    let after = if post.IsEmpty then resultValue else guard moduleId definition.Name.Name site post resultValue
    let computed =
        if post.IsEmpty then
            compute
        else
            {
                Type = resultType
                Site = site
                Form =
                    Form.Let(
                        {
                            Recursive = false
                            Bindings = [
                                { Local = resultLocal; Name = "$watchedResult"; Quantified = []; Body = compute }
                            ]
                        },
                        after
                    )
            }
    guard moduleId definition.Name.Name site pre computed

let private watchDefinition (context: Context) (moduleId: ModuleId) (definition: Definition) =
    if Set.contains definition.Name context.InvariantNames then
        definition, []
    else
        let module' = context.Modules[moduleId]
        let conditions = module'.Conditions |> List.filter (fun condition -> condition.Function = definition.Name)
        let parameters, resultType, originalBody =
            match definition.Body.Form with
            | Form.Lambda(parameters, body) -> parameters, afterArrows parameters.Length definition.Body.Type, body
            | _ -> [], definition.Body.Type, definition.Body
        let isFunction =
            match definition.Body.Form with
            | Form.Lambda _ -> true
            | _ -> false
        let guardedParameter =
            parameters |> List.exists (fun parameter -> hasInvariant context.Invariants parameter.Type)
        let guardedResult = hasInvariant context.Invariants resultType
        if conditions.IsEmpty && not guardedParameter && not guardedResult then
            definition, []
        else
            let site = max 0 definition.Body.Site
            let requires = conditions |> List.filter (fun condition -> condition.Kind = Requires)
            let ensures = conditions |> List.filter (fun condition -> condition.Kind = Ensures)
            let resultLocal = freshLocal context
            let resultValue = { Type = resultType; Site = site; Form = Form.Local(resultLocal, []) }
            let bodyFor compute =
                guardedBody
                    context
                    moduleId
                    definition
                    parameters
                    resultType
                    requires
                    ensures
                    resultLocal
                    resultValue
                    site
                    compute
            if isFunction then
                let workerName = { definition.Name with Name = definition.Name.Name + "$watched" }
                let typeArguments = definition.Quantified |> List.map (fun variable -> Type.Variable variable.Id)
                let callee = { Type = definition.Body.Type; Site = site; Form = Form.Global(workerName, typeArguments) }
                let workerCall = {
                    Type = resultType
                    Site = site
                    Form = Form.Apply(callee, parameters |> List.map (localExpr site))
                }
                let body = {
                    Type = definition.Body.Type
                    Site = site
                    Form = Form.Lambda(parameters, bodyFor workerCall)
                }
                let worker = {
                    definition with
                        Name = workerName
                        Body = rewriteSelf definition.Name workerName definition.Body
                }
                { definition with Body = body }, [ worker ]
            else
                { definition with Body = bodyFor originalBody }, []

let private addInvariants (modules: Map<ModuleId, Module>) =
    modules
    |> Map.map (fun _ module' ->
        if module'.Invariants.IsEmpty then
            module'
        else
            let present = module'.Definitions |> List.collect snd |> List.map _.Name |> Set.ofList
            let add =
                module'.Invariants
                |> List.map _.Definition
                |> List.filter (fun item -> not (present.Contains item.Name))
            if add.IsEmpty then module' else { module' with Definitions = module'.Definitions @ [ false, add ] })

let private watchedExternals =
    let variable = { Id = 0; Constraint = Constraint.Any; RecordOnly = false }
    let value = Type.Variable 0
    let once =
        Type.Function(stringType, Type.Function(stringType, Type.Function(stringType, Type.Function(intType, value))))
    let withResult =
        Type.Function(
            stringType,
            Type.Function(stringType, Type.Function(stringType, Type.Function(intType, Type.Function(value, value))))
        )
    Map.ofList [
        "Elm.Kernel.Watched.fail", { Variables = [ variable ]; Body = once }
        "Elm.Kernel.Watched.failWith", { Variables = [ variable ]; Body = withResult }
    ]

let run (modules: Map<ModuleId, Module>) : Map<ModuleId, Module> =
    let modules = addInvariants modules
    let invariantList =
        modules
        |> Map.toList
        |> List.collect (fun (moduleId, module') ->
            module'.Invariants |> List.map (fun invariant -> moduleId, module', invariant))
    let invariants =
        invariantList
        |> List.choose (fun (moduleId, module', invariant) ->
            targetName invariant |> Option.map (fun target -> target, (module', invariant)))
        |> List.groupBy fst
        |> List.map (fun (target, items) -> target, List.map snd items)
        |> Map.ofList
    let names = invariantList |> List.map (fun (_, _, invariant) -> invariant.Definition.Name) |> Set.ofList
    let context = { Modules = modules; Invariants = invariants; InvariantNames = names; NextLocal = 900_000_000 }
    modules
    |> Map.map (fun moduleId module' ->
        let workers = ResizeArray<Definition>()
        let definitions =
            module'.Definitions
            |> List.map (fun (recursive, members) ->
                recursive,
                members
                |> List.map (fun definition ->
                    let watched, extra = watchDefinition context moduleId definition
                    workers.AddRange extra
                    watched))
        let definitions =
            if workers.Count = 0 then
                definitions
            else
                definitions
                @ [
                    for worker in workers ->
                        (Functions.usedIn worker.Body |> fst |> List.contains worker.Name), [ worker ]
                ]
        {
            module' with
                Definitions = definitions
                Externals = Map.fold (fun all name scheme -> all.Add(name, scheme)) module'.Externals watchedExternals
        })
