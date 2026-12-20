/// Turns type contracts into ordinary Boolean core obligations. Their counterexamples use the same compiled replay as laws.
module internal Termacy.Elm.Compiler.ChecksRules

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

let private boolType = ChecksInput.boolType
let private arrows = Arrows.split

type Rule =
    { Definition: Definition
      Target: Type
      Text: string
      Label: string }

type Problem =
    { Definition: Definition
      Reason: string
      Hint: string }

type Prepared =
    { Modules: Map<ModuleId, Module>
      Forced: Set<GlobalName>
      Consistency: Map<GlobalName, Type>
      Obligations: Map<GlobalName, Type * bool>
      Rules: Rule list
      Problems: Problem list
      Delegates: Map<GlobalName, Set<GlobalName>>
      CrossCalls: Set<GlobalName>
      Assumptions: Map<GlobalName, Expr> }

let private selected (item: Module) =
    item.Path.Replace('\\', '/').Split('/')
    |> Array.exists (fun part -> part = "checks" || part = "tests")

let hasRules (modules: Map<ModuleId, Module>) =
    modules |> Map.exists (fun _ owner -> not owner.Invariants.IsEmpty)

let prepareWith
    (forcedProperties: Set<GlobalName>)
    (preconditions: Map<GlobalName, Expr>)
    (modules: Map<ModuleId, Module>)
    =
    let modules =
        modules
        |> Map.map (fun _ owner ->
            { owner with
                Definitions = owner.Definitions @ [ false, owner.Invariants |> List.map _.Definition ] })

    let definitions =
        modules
        |> Map.values
        |> Seq.collect Definitions.ofModule
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq

    let types =
        modules
        |> Map.values
        |> Seq.collect _.Types
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq

    let rules = ResizeArray<Rule>()
    let problems = ResizeArray<Problem>()

    for KeyValue(_, owner) in modules do
        for invariant in owner.Invariants do
            rules.Add
                { Definition = invariant.Definition
                  Target = invariant.Target
                  Text = invariant.Text
                  Label = invariant.Definition.Name.Name }

    let shortNames = rules |> Seq.countBy _.Label |> Map.ofSeq

    let qualified (rule: Rule) =
        String.concat "." (rule.Definition.Name.Module.Name @ [ rule.Definition.Name.Name ])

    let qualifiedNames = rules |> Seq.countBy qualified |> Map.ofSeq

    let rules =
        rules
        |> Seq.map (fun rule ->
            let label =
                if shortNames[rule.Label] = 1 then
                    rule.Label
                elif qualifiedNames[qualified rule] = 1 then
                    qualified rule
                else
                    rule.Definition.Name.Module.Package + "::" + qualified rule

            { rule with Label = label })
        |> List.ofSeq

    let grouped =
        rules
        |> Seq.groupBy _.Target
        |> Seq.map (fun (t, rs) -> t, List.ofSeq rs)
        |> Map.ofSeq

    let mutable nextLocal = 1000000

    let fresh () =
        nextLocal <- nextLocal + 1
        nextLocal

    let mutable forced = Set.empty
    let mutable consistency = Map.empty
    let mutable obligations = Map.empty
    let mutable delegates = Map.empty
    let mutable assumptions = Map.empty
    let mutable crossCalls = Set.empty
    let mutable made = modules

    let emit home definition =
        let owner = made[home]

        made <-
            made.Add(
                home,
                { owner with
                    Definitions = owner.Definitions @ [ false, [ definition ] ]
                    Exports = owner.Exports.Add definition.Name.Name }
            )

        forced <- forced.Add definition.Name

    let replace (home: ModuleId) (definition: Definition) =
        let owner = made[home]

        made <-
            made.Add(
                home,
                { owner with
                    Definitions =
                        owner.Definitions
                        |> List.map (fun (recursive, members: Definition list) ->
                            recursive,
                            members
                            |> List.map (fun (d: Definition) -> if d.Name = definition.Name then definition else d)) }
            )

    let expr site kind form : Expr =
        { Type = kind
          Site = site
          Form = form }

    let truth site =
        expr site boolType (Form.Constant(Constant.Bool true))

    let conjunction site items =
        List.foldBack
            (fun condition rest ->
                expr site boolType (Form.If(condition, rest, expr site boolType (Form.Constant(Constant.Bool false)))))
            items
            (truth site)

    let call site (rule: Rule) value =
        expr
            site
            boolType
            (Form.Apply(expr site rule.Definition.Body.Type (Form.Global(rule.Definition.Name, [])), [ value ]))

    let rec contains wanted active kind =
        if grouped.ContainsKey kind && wanted |> Option.forall ((=) kind) then
            true
        elif Set.contains kind active then
            false
        else
            let active = active.Add kind

            match kind with
            | Type.Function(a, b) -> contains wanted active a || contains wanted active b
            | Type.Tuple items -> items |> List.exists (contains wanted active)
            | Type.Record(fields, _) -> fields |> Map.exists (fun _ t -> contains wanted active t)
            | Type.Named(name, given) ->
                match Map.tryFind name types with
                | Some d ->
                    d.Cases
                    |> List.exists (fun (_, fields) ->
                        fields
                        |> List.exists (Types.instantiate d.Parameters given >> contains wanted active))
                | None -> given |> List.exists (contains wanted active)
            | _ -> false

    let rec validate site selected active remaining (value: Expr) =
        let direct =
            match Map.tryFind value.Type grouped with
            | Some rs ->
                rs
                |> List.filter (fun r -> selected |> Option.forall ((=) r.Definition.Name))
                |> List.map (fun r -> call site r value)
            | None -> []

        if not direct.IsEmpty then
            conjunction site direct
        elif
            value.Type = ChecksInput.intType
            || value.Type = boolType
            || Set.contains value.Type active
            || remaining = 0
        then
            truth site
        else
            let active = active.Add value.Type

            let at kind step =
                validate site selected active remaining (expr site kind (Form.Part(value, step)))

            match value.Type with
            | Type.Tuple items -> items |> List.mapi (fun i t -> at t (Step.Item i)) |> conjunction site
            | Type.Record(fields, None) ->
                fields
                |> Map.toList
                |> List.map (fun (label, t) -> at t (Step.Label label))
                |> conjunction site
            | Type.Named(name, given) when Language.primitive name = Some Primitive.List ->
                let element = given.Head

                let head =
                    { Local = fresh ()
                      Name = "item"
                      Type = element }

                let tail =
                    { Local = fresh ()
                      Name = "rest"
                      Type = value.Type }

                let check =
                    conjunction
                        site
                        [ validate site selected Set.empty remaining (expr site element (Form.Local(head.Local, [])))
                          validate
                              site
                              selected
                              Set.empty
                              (remaining - 1)
                              (expr site value.Type (Form.Local(tail.Local, []))) ]

                expr
                    site
                    boolType
                    (Form.Match(
                        value,
                        Tree.Switch(
                            Place.Subject,
                            [ Test.Nil, Tree.Leaf(0, [])
                              Test.Cons,
                              Tree.Leaf(
                                  1,
                                  [ Place.Part(Place.Subject, Step.Head, element)
                                    Place.Part(Place.Subject, Step.Tail, value.Type) ]
                              ) ],
                            None
                        ),
                        [ { Parameters = []; Body = truth site }
                          { Parameters = [ head; tail ]
                            Body = check } ]
                    ))
            | Type.Named(name, given) ->
                match Map.tryFind name types with
                | Some d when not d.Cases.IsEmpty && contains None Set.empty value.Type ->
                    let branches, tests =
                        d.Cases
                        |> List.mapi (fun index (ctor, fields) ->
                            let fields = fields |> List.map (Types.instantiate d.Parameters given)

                            let parameters =
                                fields
                                |> List.map (fun kind ->
                                    { Local = fresh ()
                                      Name = "field"
                                      Type = kind })

                            let body =
                                parameters
                                |> List.map (fun p ->
                                    validate
                                        site
                                        selected
                                        active
                                        remaining
                                        (expr site p.Type (Form.Local(p.Local, []))))
                                |> conjunction site

                            { Parameters = parameters; Body = body },
                            (Test.Case ctor,
                             Tree.Leaf(
                                 index,
                                 fields
                                 |> List.mapi (fun i kind -> Place.Part(Place.Subject, Step.Argument(ctor, i), kind))
                             )))
                        |> List.unzip

                    expr site boolType (Form.Match(value, Tree.Switch(Place.Subject, tests, None), branches))
                | _ -> truth site
            | _ -> truth site

    let rec incomplete active kind =
        if Set.contains kind active then
            true
        else
            let active = active.Add kind

            match kind with
            | Type.Function _ -> true
            | Type.Tuple items -> items |> List.exists (incomplete active)
            | Type.Record(fields, _) -> fields |> Map.exists (fun _ t -> incomplete active t)
            | Type.Named(name, _) when Language.primitive name = Some Primitive.List -> true
            | Type.Named(name, given) when not (grouped.ContainsKey kind) ->
                match Map.tryFind name types with
                | Some d ->
                    d.Cases
                    |> List.exists (fun (_, fields) ->
                        fields
                        |> List.exists (Types.instantiate d.Parameters given >> incomplete active))
                | None -> given |> List.exists (incomplete active)
            | _ -> false

    let isFunction =
        function
        | Type.Function _ -> true
        | _ -> false

    let rec freeLocals (item: Expr) : Set<Local> =
        let rec go (e: Expr) =
            match e.Form with
            | Form.Local(local, _) -> Set.singleton local
            | _ -> Exprs.children e.Form |> List.map go |> Set.unionMany

        go item

    /// Guarded values handed to a function-valued head: they get out through the caller's function, so each must keep the rules.
    let rec handedOff (item: Expr) : Expr list =
        let rec go (e: Expr) =
            match e.Form with
            | Form.Apply(head, args) ->
                let here =
                    match head.Form with
                    | Form.Global _
                    | Form.External _
                    | Form.Constructor _ -> []
                    | _ -> args |> List.filter (fun a -> grouped.ContainsKey a.Type)

                here @ List.collect go (Exprs.children e.Form)
            | _ -> Exprs.children e.Form |> List.collect go

        match item.Form with
        | Form.Lambda(_, body) -> go body
        | _ -> go item

    for KeyValue(target, rs) in grouped do
        let home = rs.Head.Definition.Name.Module
        let site = rs.Head.Definition.Body.Site

        let parameter =
            { Local = fresh ()
              Name = "candidate"
              Type = target }

        let check =
            validate site None Set.empty 3 (expr site target (Form.Local(parameter.Local, [])))

        let body =
            expr site boolType (Form.If(check, expr site boolType (Form.Constant(Constant.Bool false)), truth site))

        let name =
            { Module = home
              Name = "$inhabited/" + rs.Head.Definition.Name.Name }

        emit
            home
            { Name = name
              Quantified = []
              Body = expr site (Type.Function(target, boolType)) (Form.Lambda([ parameter ], body)) }

        consistency <- consistency.Add(name, target)

    for KeyValue(_, owner) in modules do
        for _, members in owner.Definitions do
            for definition in members do
                if
                    owner.Exports.Contains definition.Name.Name
                    && not (rules |> Seq.exists (fun r -> r.Definition.Name = definition.Name))
                then
                    let arguments, result = arrows definition.Body.Type

                    let parameters, body =
                        match definition.Body.Form with
                        | Form.Lambda(ps, body) -> ps, body
                        | _ -> [], definition.Body

                    let escapes = handedOff body

                    if contains None Set.empty result || not escapes.IsEmpty then
                        let rec providers active (body: Expr) : Set<GlobalName> =
                            match body.Form with
                            | Form.Global(callee, _) when not (active |> Set.contains callee) ->
                                match Map.tryFind callee definitions with
                                | Some called when
                                    callee.Module <> owner.Id
                                    && contains None Set.empty (snd (arrows called.Body.Type))
                                    ->
                                    Set.singleton callee
                                | Some called when callee.Module = owner.Id -> providers (active.Add callee) called.Body
                                | _ -> Set.empty
                            | _ -> Exprs.children body.Form |> List.map (providers active) |> Set.unionMany

                        let cross = providers Set.empty body
                        let site = definition.Body.Site
                        let dataParameters = parameters |> List.filter (fun p -> not (isFunction p.Type))

                        let values =
                            parameters |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))

                        let resultValue =
                            expr
                                site
                                result
                                (Form.Apply(expr site definition.Body.Type (Form.Global(definition.Name, [])), values))

                        let dataLocals = dataParameters |> List.map _.Local |> Set.ofList
                        let resultInvolves target = contains (Some target) Set.empty result

                        let escapedFor target =
                            escapes
                            |> List.filter (fun e -> e.Type = target && Set.isSubset (freeLocals e) dataLocals)

                        let escapedOutside target =
                            escapes
                            |> List.filter (fun e -> e.Type = target && not (Set.isSubset (freeLocals e) dataLocals))

                        for KeyValue(target, rs) in grouped do
                            let involves = resultInvolves target
                            let escaped = escapedFor target
                            let outside = escapedOutside target

                            if involves || not escaped.IsEmpty || not outside.IsEmpty then
                                for rule in rs do
                                    let chosen = if involves then parameters else dataParameters

                                    let chosenValues =
                                        chosen |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))

                                    let entry =
                                        match Map.tryFind definition.Name preconditions with
                                        | Some condition -> [ expr site boolType (Form.Apply(condition, chosenValues)) ]
                                        | None -> []

                                    let chosenAssumptions =
                                        ((chosenValues |> List.map (validate site None Set.empty 3)) @ entry)
                                        |> conjunction site

                                    let checks =
                                        (if involves then
                                             [ validate site (Some rule.Definition.Name) Set.empty 3 resultValue ]
                                         else
                                             [])
                                        @ (escaped |> List.map (validate site (Some rule.Definition.Name) Set.empty 3))

                                    let check = conjunction site checks
                                    let wrapped = expr site boolType (Form.If(chosenAssumptions, check, truth site))

                                    let kind =
                                        List.foldBack
                                            (fun (p: Parameter) rest -> Type.Function(p.Type, rest))
                                            chosen
                                            boolType

                                    let name =
                                        { Module = owner.Id
                                          Name = definition.Name.Name + "/" + rule.Label }

                                    let body' =
                                        if chosen.IsEmpty then
                                            wrapped
                                        else
                                            expr site kind (Form.Lambda(chosen, wrapped))

                                    emit
                                        owner.Id
                                        { Name = name
                                          Quantified = (if involves then definition.Quantified else [])
                                          Body = body' }

                                    assumptions <-
                                        assumptions.Add(
                                            name,
                                            if chosen.IsEmpty then
                                                chosenAssumptions
                                            else
                                                expr site kind (Form.Lambda(chosen, chosenAssumptions))
                                        )

                                    let bounded =
                                        ((if involves then [ result ] else [])
                                         @ (chosen |> List.map _.Type)
                                         @ (escaped |> List.map _.Type)
                                         |> List.exists (incomplete Set.empty))
                                        || not outside.IsEmpty

                                    obligations <- obligations.Add(name, (target, bounded))

                                    if not cross.IsEmpty then
                                        crossCalls <- crossCalls.Add name
                                        delegates <- delegates.Add(name, cross)
    // Ordinary laws under checks/ or tests/ assume every rule of each argument, so an invalid value can never refute them,
    // and generated cases are valid by construction.
    for KeyValue(_, owner) in modules do
        if
            selected owner
            || forcedProperties |> Set.exists (fun name -> name.Module = owner.Id)
        then
            for _, members in owner.Definitions do
                for definition in members do
                    if
                        (selected owner || forcedProperties.Contains definition.Name)
                        && owner.Exports.Contains definition.Name.Name
                        && snd (arrows definition.Body.Type) = boolType
                        && not (rules |> Seq.exists (fun r -> r.Definition.Name = definition.Name))
                    then
                        match definition.Body.Form with
                        | Form.Lambda(parameters, body) ->
                            let site = definition.Body.Site

                            let values =
                                parameters |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))

                            let premise =
                                values |> List.map (validate site None Set.empty 3) |> conjunction site

                            assumptions <-
                                assumptions.Add(
                                    definition.Name,
                                    expr site definition.Body.Type (Form.Lambda(parameters, premise))
                                )

                            let wrapped = expr site boolType (Form.If(premise, body, truth site))

                            replace
                                owner.Id
                                { definition with
                                    Body = expr site definition.Body.Type (Form.Lambda(parameters, wrapped)) }
                        | _ -> ()

    let assumptions =
        assumptions
        |> Map.map (fun property body ->
            let name =
                { property with
                    Name = "$eligible/" + property.Name }

            let owner = made[property.Module]

            let definition =
                { Name = name
                  Quantified = []
                  Body = body }

            made <-
                made.Add(
                    owner.Id,
                    { owner with
                        Definitions = owner.Definitions @ [ false, [ definition ] ] }
                )

            expr body.Site body.Type (Form.Global(name, [])))

    { Modules = made
      Forced = forced
      Consistency = consistency
      Obligations = obligations
      Rules = List.ofSeq rules
      Problems = List.ofSeq problems
      Delegates = delegates
      CrossCalls = crossCalls
      Assumptions = assumptions }

let prepare modules = prepareWith Set.empty Map.empty modules
