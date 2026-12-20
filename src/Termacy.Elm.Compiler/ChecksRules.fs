/// Turns type contracts into ordinary Boolean core obligations. Their counterexamples use the same compiled replay as laws.
module internal Termacy.Elm.Compiler.ChecksRules

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

let private boolType = ChecksInput.boolType
let private arrows kind =
    let rec loop args = function Type.Function(a, b) -> loop (a :: args) b | result -> List.rev args, result
    loop [] kind

type Rule = { Definition: Definition; Target: Type; Text: string }
type Problem = { Definition: Definition; Reason: string; Hint: string }
type Prepared =
    { Modules: Map<ModuleId, Module>; Forced: Set<GlobalName>; Consistency: Map<GlobalName, Type>
      Obligations: Map<GlobalName, Type * bool>; Rules: Rule list; Problems: Problem list
      Delegates: Map<GlobalName, GlobalName>; CrossCalls: Set<GlobalName> }

let private annotated (annotation: Located<TypeSyntax>) =
    match annotation.Value with
    | TypeApplication({ Value = TypeName name }, [ _ ]) -> List.tryLast name.Value = Some "Rule"
    | _ -> false

let hasRules (modules: Map<ModuleId, Module>) =
    modules |> Map.exists (fun _ owner -> owner.Annotations |> Map.exists (fun _ annotation -> annotated annotation))

let prepare (modules: Map<ModuleId, Module>) =
    let definitions = modules |> Map.values |> Seq.collect (fun m -> m.Definitions |> List.collect snd) |> Seq.map (fun d -> d.Name, d) |> Map.ofSeq
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun d -> d.Name, d) |> Map.ofSeq
    let rules = ResizeArray<Rule>()
    let problems = ResizeArray<Problem>()
    for KeyValue(_, owner) in modules do
        for KeyValue(name, annotation) in owner.Annotations do
            if annotated annotation then
                let definition = definitions[name]
                let args, result = arrows definition.Body.Type
                match args, result with
                | [ Type.Named(target, _) as kind ], result when result = boolType ->
                    match Map.tryFind target types with
                    | Some t when target.Module = owner.Id && not t.Cases.IsEmpty && t.Cases |> List.forall (fun (c, _) -> not (owner.Exports.Contains c.Name)) ->
                        let range = owner.Sites[definition.Body.Site]
                        let start = owner.SourceText.LastIndexOf('\n', max 0 (annotation.Range.Start.Offset - 1)) + 1
                        let finish = min owner.SourceText.Length range.End.Offset
                        let text = if finish >= start then owner.SourceText.Substring(start, finish - start) else ""
                        rules.Add { Definition = definition; Target = kind; Text = text }
                    | _ -> problems.Add { Definition = definition; Reason = "Rule must describe an opaque type declared in this module"; Hint = "Declare the rule beside the type and hide its constructors in the exposing list." }
                | _ -> problems.Add { Definition = definition; Reason = "Rule annotation must resolve to one concrete data argument and Bool"; Hint = "Use type alias Rule a = a -> Bool and annotate a concrete opaque type." }
    let grouped = rules |> Seq.groupBy _.Target |> Seq.map (fun (t, rs) -> t, List.ofSeq rs) |> Map.ofSeq
    let mutable nextLocal = 1000000
    let fresh () = nextLocal <- nextLocal + 1; nextLocal
    let mutable forced = Set.empty
    let mutable consistency = Map.empty
    let mutable obligations = Map.empty
    let mutable delegates = Map.empty
    let mutable crossCalls = Set.empty
    let mutable made = modules
    let emit home definition =
        let owner = made[home]
        made <- made.Add(home, { owner with Definitions = owner.Definitions @ [ false, [ definition ] ]; Exports = owner.Exports.Add definition.Name.Name })
        forced <- forced.Add definition.Name
    let expr site kind form : Expr = { Type = kind; Site = site; Form = form }
    let truth site = expr site boolType (Form.Constant(Constant.Bool true))
    let conjunction site items =
        List.foldBack (fun condition rest -> expr site boolType (Form.If(condition, rest, expr site boolType (Form.Constant(Constant.Bool false))))) items (truth site)
    let call site (rule: Rule) value = expr site boolType (Form.Apply(expr site rule.Definition.Body.Type (Form.Global(rule.Definition.Name, [])), [ value ]))
    let rec contains wanted active kind =
        if grouped.ContainsKey kind && wanted |> Option.forall ((=) kind) then true
        elif Set.contains kind active then false
        else
            let active = active.Add kind
            match kind with
            | Type.Function(a, b) -> contains wanted active a || contains wanted active b
            | Type.Tuple items -> items |> List.exists (contains wanted active)
            | Type.Record(fields, _) -> fields |> Map.exists (fun _ t -> contains wanted active t)
            | Type.Named(name, given) ->
                match Map.tryFind name types with
                | Some d -> d.Cases |> List.exists (fun (_, fields) -> fields |> List.exists (Types.instantiate d.Parameters given >> contains wanted active))
                | None -> given |> List.exists (contains wanted active)
            | _ -> false
    let rec validate site selected active remaining (value: Expr) =
        let direct =
            match Map.tryFind value.Type grouped with
            | Some rs -> rs |> List.filter (fun r -> selected |> Option.forall ((=) r.Definition.Name)) |> List.map (fun r -> call site r value)
            | None -> []
        if not direct.IsEmpty then conjunction site direct
        elif value.Type = ChecksInput.intType || value.Type = boolType || Set.contains value.Type active || remaining = 0 then truth site
        else
            let active = active.Add value.Type
            let at kind step = validate site selected active remaining (expr site kind (Form.Part(value, step)))
            match value.Type with
            | Type.Tuple items -> items |> List.mapi (fun i t -> at t (Step.Item i)) |> conjunction site
            | Type.Record(fields, None) -> fields |> Map.toList |> List.map (fun (label, t) -> at t (Step.Label label)) |> conjunction site
            | Type.Named(name, given) when name.Module.Name = [ "List" ] && name.Module.Package = "elm/core@1.0.5" ->
                let element = given.Head
                let head = { Local = fresh (); Name = "item"; Type = element }
                let tail = { Local = fresh (); Name = "rest"; Type = value.Type }
                let check = conjunction site [ validate site selected Set.empty remaining (expr site element (Form.Local(head.Local, []))); validate site selected Set.empty (remaining - 1) (expr site value.Type (Form.Local(tail.Local, []))) ]
                expr site boolType (Form.Match(value, Tree.Switch(Place.Subject, [ Test.Nil, Tree.Leaf(0, []); Test.Cons, Tree.Leaf(1, [ Place.Part(Place.Subject, Step.Head, element); Place.Part(Place.Subject, Step.Tail, value.Type) ]) ], None), [ { Parameters = []; Body = truth site }; { Parameters = [ head; tail ]; Body = check } ]))
            | Type.Named(name, given) ->
                match Map.tryFind name types with
                | Some d when not d.Cases.IsEmpty ->
                    let branches, tests =
                        d.Cases |> List.mapi (fun index (ctor, fields) ->
                            let fields = fields |> List.map (Types.instantiate d.Parameters given)
                            let parameters = fields |> List.map (fun kind -> { Local = fresh (); Name = "field"; Type = kind })
                            let body = parameters |> List.map (fun p -> validate site selected active remaining (expr site p.Type (Form.Local(p.Local, [])))) |> conjunction site
                            { Parameters = parameters; Body = body }, (Test.Case ctor, Tree.Leaf(index, fields |> List.mapi (fun i kind -> Place.Part(Place.Subject, Step.Argument(ctor, i), kind))))) |> List.unzip
                    expr site boolType (Form.Match(value, Tree.Switch(Place.Subject, tests, None), branches))
                | _ -> truth site
            | _ -> truth site
    let rec incomplete active kind =
        if Set.contains kind active then true
        else
            let active = active.Add kind
            match kind with
            | Type.Function _ -> true
            | Type.Tuple items -> items |> List.exists (incomplete active)
            | Type.Record(fields, _) -> fields |> Map.exists (fun _ t -> incomplete active t)
            | Type.Named(name, given) when name.Module.Name = [ "List" ] && name.Module.Package = "elm/core@1.0.5" -> true
            | Type.Named(name, given) when not (grouped.ContainsKey kind) ->
                match Map.tryFind name types with
                | Some d -> d.Cases |> List.exists (fun (_, fields) -> fields |> List.exists (Types.instantiate d.Parameters given >> incomplete active))
                | None -> given |> List.exists (incomplete active)
            | _ -> false
    for KeyValue(target, rs) in grouped do
        let home = rs.Head.Definition.Name.Module
        let site = rs.Head.Definition.Body.Site
        let parameter = { Local = fresh (); Name = "candidate"; Type = target }
        let check = validate site None Set.empty 3 (expr site target (Form.Local(parameter.Local, [])))
        let body = expr site boolType (Form.If(check, expr site boolType (Form.Constant(Constant.Bool false)), truth site))
        let name = { Module = home; Name = "$inhabited/" + rs.Head.Definition.Name.Name }
        emit home { Name = name; Quantified = []; Body = expr site (Type.Function(target, boolType)) (Form.Lambda([ parameter ], body)) }
        consistency <- consistency.Add(name, target)
    for KeyValue(_, owner) in modules do
        for _, members in owner.Definitions do
            for definition in members do
                if owner.Exports.Contains definition.Name.Name && not (rules |> Seq.exists (fun r -> r.Definition.Name = definition.Name)) then
                    let arguments, result = arrows definition.Body.Type
                    if contains None Set.empty result then
                        let body = match definition.Body.Form with Form.Lambda(_, body) -> body | _ -> definition.Body
                        let direct =
                            let safe = function { Form = Form.Local _ | Form.Constant _ } -> true | _ -> false
                            match body.Form with
                            | Form.Apply({ Form = Form.Global(callee, _) }, args) when callee.Module <> owner.Id && args |> List.forall safe -> Some callee
                            | Form.Global(callee, _) when callee.Module <> owner.Id -> Some callee
                            | _ -> None
                        let rec crosses active (body: Expr) =
                            match body.Form with
                            | Form.Global(callee, _) when not (active |> Set.contains callee) ->
                                match Map.tryFind callee definitions with
                                | Some called when callee.Module <> owner.Id && contains None Set.empty (snd (arrows called.Body.Type)) -> true
                                | Some called -> crosses (active.Add callee) called.Body
                                | None -> false
                            | Form.Apply(head, args) -> (head :: args) |> List.exists (crosses active)
                            | Form.Tuple items | Form.List items -> items |> List.exists (crosses active)
                            | Form.Record fields -> fields |> List.exists (snd >> crosses active)
                            | Form.Update(value, fields) -> crosses active value || fields |> List.exists (snd >> crosses active)
                            | Form.Lambda(_, body) | Form.Part(body, _) | Form.Negate body -> crosses active body
                            | Form.If(a, b, c) -> [ a; b; c ] |> List.exists (crosses active)
                            | Form.Let(g, body) -> crosses active body || g.Bindings |> List.exists (fun b -> crosses active b.Body)
                            | Form.Match(value, _, branches) -> crosses active value || branches |> List.exists (fun b -> crosses active b.Body)
                            | _ -> false
                        let cross = crosses Set.empty body
                        let parameters = arguments |> List.map (fun t -> { Local = fresh (); Name = "argument"; Type = t })
                        let site = definition.Body.Site
                        let values = parameters |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))
                        let assumptions = values |> List.map (validate site None Set.empty 3) |> conjunction site
                        let resultValue = expr site result (Form.Apply(expr site definition.Body.Type (Form.Global(definition.Name, [])), values))
                        for KeyValue(target, rs) in grouped do
                            for rule in (if contains (Some target) Set.empty result then rs else []) do
                                let check = validate site (Some rule.Definition.Name) Set.empty 3 resultValue
                                let body = expr site boolType (Form.If(assumptions, check, truth site))
                                let kind = List.foldBack (fun t rest -> Type.Function(t, rest)) arguments boolType
                                let name = { Module = owner.Id; Name = definition.Name.Name + "/" + rule.Definition.Name.Name }
                                let body = if parameters.IsEmpty then body else expr site kind (Form.Lambda(parameters, body))
                                emit owner.Id { Name = name; Quantified = definition.Quantified; Body = body }
                                obligations <- obligations.Add(name, (target, (result :: arguments) |> List.exists (incomplete Set.empty)))
                                if cross then crossCalls <- crossCalls.Add name
                                match direct with
                                | Some callee when snd (arrows definitions[callee].Body.Type) = result -> delegates <- delegates.Add(name, callee)
                                | _ -> ()
    { Modules = made; Forced = forced; Consistency = consistency; Obligations = obligations; Rules = List.ofSeq rules; Problems = List.ofSeq problems; Delegates = delegates; CrossCalls = crossCalls }
