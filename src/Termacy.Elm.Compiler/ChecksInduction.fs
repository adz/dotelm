/// Solver-only induction steps. Their models are never replay witnesses: a step need not be reachable.
module internal Termacy.Elm.Compiler.ChecksInduction

open System.Collections.Generic
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

exception private Unsupported

let private truth site : Expr = { Site = site; Type = ChecksInput.boolType; Form = Form.Constant(Constant.Bool true) }
let private expr site kind form : Expr = { Site = site; Type = kind; Form = form }

let private conjunction site a b =
    expr site ChecksInput.boolType (Form.If(a, b, expr site ChecksInput.boolType (Form.Constant(Constant.Bool false))))

let private apply site (head: Expr) args =
    let kinds, result = Arrows.split head.Type
    if List.length args > kinds.Length then raise Unsupported
    expr site (Arrows.make (List.skip (List.length args) kinds) result) (Form.Apply(head, args))

let private references (item: Expr) =
    let names = HashSet<GlobalName>()
    let rec walk (item: Expr) =
        match item.Form with
        | Form.Global(name, _) -> names.Add name |> ignore
        | _ -> ()
        Exprs.children item.Form |> List.iter walk
    walk item
    names

/// The definitions reachable from `start`, `start` included.
let private reachable (definitions: Map<GlobalName, Definition>) start =
    let seen = HashSet<GlobalName>()
    let rec collect name =
        if seen.Add name then
            match Map.tryFind name definitions with
            | Some definition ->
                for reference in references definition.Body do
                    collect reference
            | None -> ()
    collect start
    seen

/// A helper that calls `target` again would receive the rewritten target, whose own recursive call is already
/// assumed; refuse induction rather than trust that cycle. `allowed` may refer to it (the target itself, and the
/// one obligation that calls it).
let private reenters (definitions: Map<GlobalName, Definition>) start target allowed =
    reachable definitions start
    |> Seq.exists (fun name -> not (Set.contains name allowed) && (references definitions[name].Body).Contains target)

/// Induction on one argument of `definition`: every call of `target` in its body must be on a strictly smaller
/// value of that argument (a part of it, or a non-negative Int minus a positive literal) and is replaced by
/// `replaceCall`; `solve` then checks the rewritten definition for each case of the argument.
let private induct (context: ChecksTranslate.Context) (root: Definition) target replaceCall solve =
    let types = context.Types
    let primary =
        function
        | Type.Named(name, _) when Language.primitive name = Some Primitive.List -> true
        | Type.Named(name, _) -> types |> Map.tryFind name |> Option.exists (fun t -> not t.Cases.IsEmpty)
        | _ -> false
    match root.Body.Form with
    | Form.Lambda(parameters, body) when not parameters.IsEmpty ->
        parameters
        |> List.indexed
        |> List.truncate 8
        |> List.tryPick (fun (index, parameter) ->
            if parameter.Type <> ChecksInput.intType && not (primary parameter.Type) then
                None
            else
                try
                    let numeric = parameter.Type = ChecksInput.intType
                    let mutable fresh = 3000000
                    let mutable replaced = 0
                    let mutable unresolved = false
                    let mutable work = 0
                    let freshLocal () =
                        fresh <- fresh + 1
                        fresh
                    let rec descendant env (value: Expr) =
                        match value.Form with
                        | Form.Local(local, _) -> Map.tryFind local env
                        | Form.Part(target, _) -> descendant env target |> Option.map ((+) 1)
                        | _ -> None
                    // The only decreasing Int call the induction can vouch for is
                    // "parameter minus a positive literal"; anything else may not be smaller.
                    let numericDescent env (next: Expr) =
                        match next.Form with
                        | Form.Apply({ Form = Form.Global(name, _) }, [ before; step ]) when
                            name.Module.Name = [ "Basics" ] && name.Name = "sub"
                            ->
                            (match descendant env before with
                             | Some 0 -> true
                             | _ -> false)
                            && (match step.Form with
                                | Form.Constant(Constant.Number(Integer n)) -> n > bigint.Zero
                                | _ -> false)
                        | _ -> false
                    let rec rewrite depth env (item: Expr) =
                        work <- work + 1
                        if depth > 128 || work > 20000 then raise Unsupported
                        let go = rewrite (depth + 1) env
                        let form =
                            match item.Form with
                            | Form.Apply({ Form = Form.Global(name, _) }, args) when
                                name = target && args.Length = parameters.Length
                                ->
                                let next = args[index]
                                let smaller =
                                    if numeric then
                                        numericDescent env next
                                    else
                                        descendant env next |> Option.exists (fun d -> d > 0)
                                if not smaller then
                                    unresolved <- true
                                    item.Form
                                else
                                    replaced <- replaced + 1
                                    replaceCall freshLocal numeric index parameter item (List.map go args)
                            | Form.Global(name, _) when name = target ->
                                unresolved <- true
                                item.Form
                            | Form.Apply(head, args) -> Form.Apply(go head, List.map go args)
                            | Form.If(a, b, c) -> Form.If(go a, go b, go c)
                            | Form.Lambda(ps, value) -> Form.Lambda(ps, go value)
                            | Form.Tuple items -> Form.Tuple(List.map go items)
                            | Form.List items -> Form.List(List.map go items)
                            | Form.Record fields ->
                                Form.Record(fields |> List.map (fun (label, value) -> label, go value))
                            | Form.Update(target, fields) ->
                                Form.Update(go target, fields |> List.map (fun (label, value) -> label, go value))
                            | Form.Part(target, step) -> Form.Part(go target, step)
                            | Form.Negate target -> Form.Negate(go target)
                            | Form.Let(group, value) ->
                                let mutable scope = env
                                let bindings =
                                    group.Bindings
                                    |> List.map (fun binding ->
                                        let body = rewrite (depth + 1) scope binding.Body
                                        match descendant scope binding.Body with
                                        | Some d when binding.Body.Type = parameter.Type ->
                                            scope <- scope.Add(binding.Local, d)
                                        | _ -> ()
                                        { binding with Body = body })
                                Form.Let({ group with Bindings = bindings }, rewrite (depth + 1) scope value)
                            | Form.Match(subject, tree, branches) ->
                                let bound = Dictionary<Local, int option>()
                                let rec at =
                                    function
                                    | Place.Subject -> descendant env subject
                                    | Place.Part(parent, _, _) -> at parent |> Option.map ((+) 1)
                                let rec leaves =
                                    function
                                    | Tree.Leaf(i, places) ->
                                        for p, place in List.zip branches[i].Parameters places do
                                            if p.Type = parameter.Type then
                                                let depth = at place
                                                bound[p.Local] <-
                                                    match bound.TryGetValue p.Local with
                                                    | true, Some before when depth.IsSome ->
                                                        Some(min before depth.Value)
                                                    | true, _ -> None
                                                    | _ -> depth
                                    | Tree.Switch(_, cases, otherwise) ->
                                        List.iter (snd >> leaves) cases
                                        Option.iter leaves otherwise
                                leaves tree
                                let branches =
                                    branches
                                    |> List.map (fun branch ->
                                        let scope =
                                            (env, branch.Parameters)
                                            ||> List.fold (fun scope p ->
                                                match bound.TryGetValue p.Local with
                                                | true, Some d -> Map.add p.Local d scope
                                                | _ -> Map.remove p.Local scope)
                                        { branch with Body = rewrite (depth + 1) scope branch.Body })
                                Form.Match(go subject, tree, branches)
                            | Form.Constant _
                            | Form.Local _
                            | Form.Global _
                            | Form.External _
                            | Form.Constructor _ -> item.Form
                        { item with Form = form }
                    let rewritten = {
                        root with
                            Body = {
                                root.Body with
                                    Form = Form.Lambda(parameters, rewrite 0 (Map.ofList [ parameter.Local, 0 ]) body)
                            }
                    }
                    if replaced = 0 || unresolved then
                        None
                    else
                        let alternatives =
                            if numeric then
                                [ None ]
                            else
                                match parameter.Type with
                                | Type.Named(name, _) when Language.primitive name = Some Primitive.List -> [
                                    Some None
                                    Some(Some None)
                                  ]
                                | Type.Named(name, _) ->
                                    types[name].Cases |> List.map (fun case -> Some(Some(Some case)))
                                | _ -> raise Unsupported
                        if alternatives.Length > 16 then raise Unsupported
                        let plans =
                            alternatives
                            |> List.map (fun alternative ->
                                let slots = ResizeArray<bool>()
                                let mutable parts = 0
                                let slot bit =
                                    slots.Add bit
                                    slots.Count - 1
                                let shape kind form : ChecksInput.Shape = { Type = kind; Form = form }
                                let rec input active kind =
                                    parts <- parts + 1
                                    if parts > 256 then raise Unsupported
                                    let form =
                                        if kind = ChecksInput.intType then
                                            ChecksInput.Whole(slot false)
                                        elif kind = ChecksInput.boolType then
                                            ChecksInput.Bit(slot true)
                                        elif kind = parameter.Type || Set.contains kind active then
                                            ChecksInput.Text(slot false)
                                        else
                                            let active = Set.add kind active
                                            match kind with
                                            | Type.Unit -> ChecksInput.Unit
                                            | Type.Tuple items -> ChecksInput.Tuple(List.map (input active) items)
                                            | Type.Record(fields, None) ->
                                                ChecksInput.Record(
                                                    fields
                                                    |> Map.toList
                                                    |> List.map (fun (label, kind) -> label, input active kind)
                                                )
                                            | Type.Named(name, _) when
                                                Language.primitive name
                                                |> Option.exists (fun p -> p = Primitive.String || p = Primitive.List)
                                                ->
                                                ChecksInput.Text(slot false)
                                            | Type.Named(name, given) ->
                                                match Map.tryFind name types with
                                                | Some definition when not definition.Cases.IsEmpty ->
                                                    let choices =
                                                        definition.Cases
                                                        |> List.map (fun (ctor, fields) ->
                                                            shape
                                                                kind
                                                                (ChecksInput.Case(
                                                                    ctor,
                                                                    given,
                                                                    List.map
                                                                        (Types.instantiate
                                                                            definition.Parameters
                                                                            given
                                                                         >> input active)
                                                                        fields
                                                                )))
                                                    let rec choose (choices: ChecksInput.Shape list) =
                                                        match choices with
                                                        | [ one ] -> one.Form
                                                        | first :: rest ->
                                                            ChecksInput.Select(
                                                                slot true,
                                                                first,
                                                                shape kind (choose rest)
                                                            )
                                                        | _ -> raise Unsupported
                                                    choose choices
                                                | _ -> raise Unsupported
                                            | _ -> raise Unsupported
                                    shape kind form
                                let arguments =
                                    parameters
                                    |> List.mapi (fun i p ->
                                        if i <> index || numeric then
                                            input Set.empty p.Type
                                        else
                                            match alternative, p.Type with
                                            | Some None, _ -> shape p.Type ChecksInput.Nil
                                            | Some(Some None), Type.Named(_, [ element ]) ->
                                                shape
                                                    p.Type
                                                    (ChecksInput.Cons(
                                                        input Set.empty element,
                                                        shape p.Type (ChecksInput.Text(slot false))
                                                    ))
                                            | Some(Some(Some(ctor, fields))), Type.Named(_, given) ->
                                                shape
                                                    p.Type
                                                    (ChecksInput.Case(
                                                        ctor,
                                                        given,
                                                        List.map
                                                            (Types.instantiate types[ctor.Type].Parameters given
                                                             >> input Set.empty)
                                                            fields
                                                    ))
                                            | _ -> raise Unsupported)
                                ({ Arguments = arguments; Bits = slots.ToArray(); Bounded = false; Sizes = [||] }
                                : ChecksInput.Plan))
                        let valid = solve rewritten plans
                        if valid then
                            Some(
                                if numeric then
                                    $"well-founded induction on nonnegative decreasing Int argument {parameter.Name}; checked 64-bit arithmetic"
                                else
                                    $"structural induction on argument {parameter.Name}; constructor cases and strict subterms; checked 64-bit arithmetic"
                            )
                        else
                            None
                with Unsupported ->
                    None)
    | _ -> None

/// Solves the rewritten program for every case of the inducted argument, within two seconds in all. Its models are
/// never replay witnesses: a case need not be reachable.
let private solveCases (context: ChecksTranslate.Context) z3 definitions contracts (obligation: Definition) plans =
    let context = {
        context with
            Definitions = definitions
            Types = Map.empty
            InputRules = Map.empty
            Contracts = contracts
    }
    let started = System.Environment.TickCount64
    plans
    |> List.forall (fun plan ->
        let remaining = 2000L - (System.Environment.TickCount64 - started)
        remaining > 0L
        && ChecksZ3.solve context { z3 with Timeout = min z3.Timeout (max 1 (int remaining / 2)) } obligation plan = ChecksOutcome.Valid)

/// A check that calls itself: each recursive call on a smaller argument is assumed true when that argument meets the
/// check's assumptions.
let prove (context: ChecksTranslate.Context) z3 (eligibility: Expr option) (root: Definition) =
    let definitions = context.Definitions
    match root.Body.Form with
    | Form.Lambda(_, body) when
        body.Type = ChecksInput.boolType && not (reenters definitions root.Name root.Name (Set.singleton root.Name))
        ->
        let replaceCall freshLocal numeric index (parameter: Parameter) (item: Expr) (args: Expr list) =
            let bindings =
                args |> List.map (fun arg -> { Local = freshLocal (); Name = "smaller"; Quantified = []; Body = arg })
            let values = bindings |> List.map (fun b -> expr item.Site b.Body.Type (Form.Local(b.Local, [])))
            let allowed =
                eligibility
                |> Option.map (fun guard -> apply item.Site guard values)
                |> Option.defaultValue (truth item.Site)
            let check =
                if not numeric then
                    allowed
                else
                    let compare view a b =
                        let kind =
                            Type.Function(ChecksInput.intType, Type.Function(ChecksInput.intType, ChecksInput.boolType))
                        apply item.Site (expr item.Site kind (Form.External(view, []))) [ a; b ]
                    let zero = expr item.Site ChecksInput.intType (Form.Constant(Constant.Number(Integer 0I)))
                    let before = expr item.Site parameter.Type (Form.Local(parameter.Local, []))
                    conjunction
                        item.Site
                        (compare "Elm.Kernel.Utils.ge" values[index] zero)
                        (conjunction item.Site (compare "Elm.Kernel.Utils.lt" values[index] before) allowed)
            Form.Let({ Recursive = false; Bindings = bindings }, check)
        induct context root root.Name replaceCall (fun rewritten plans ->
            solveCases context z3 (definitions.Add(root.Name, rewritten)) Map.empty rewritten plans)
    | _ -> None

let private occurrences target (item: Expr) =
    let rec count (item: Expr) =
        let own =
            match item.Form with
            | Form.Global(name, _) when name = target -> 1
            | _ -> 0
        own + (Exprs.children item.Form |> List.sumBy count)
    count item

/// The `ensures` obligation of a recursive function, `\args -> if requires then let result = f args in ensures`:
/// f is unfolded once, and each of its recursive calls on a strictly smaller argument becomes a fresh value that
/// keeps the same promise, provided that call meets f's requires and the obligation's assumptions (otherwise it
/// faults, and nothing is proved). The obligation must call f once, on its own parameters, and nothing else it
/// reaches may call f, so the promise is never assumed for an argument that is not smaller.
let proveRecursive (context: ChecksTranslate.Context) z3 (eligibility: Expr option) (obligation: Definition) =
    let definitions = context.Definitions
    // Guards `if c then rest else True`, outermost first, down to the binding of the call's result.
    let rec peel guards (item: Expr) =
        match item.Form with
        | Form.If(condition, rest, { Form = Form.Constant(Constant.Bool true) }) -> peel (condition :: guards) rest
        | Form.Let({ Recursive = false; Bindings = [ result ] }, ensures) when not guards.IsEmpty ->
            Some(List.rev guards, result, ensures)
        | _ -> None
    match obligation.Body.Form with
    | Form.Lambda(parameters, body) ->
        match peel [] body with
        | None -> None
        | Some(guards, result, ensures) ->
            // A guard that is true for every value (an input-rules check whose branches all end in True) says nothing
            // about a smaller argument, and an opaque one cannot be taken apart: the hypothesis leaves it out.
            // True for every value and never faults: only constants, conditions that are themselves always true, and
            // matches or predicate calls on plain locals and their parts.
            let rec plain (item: Expr) =
                match item.Form with
                | Form.Local _ -> true
                | Form.Part(target, _) -> plain target
                | _ -> false
            let rec always seen (item: Expr) =
                match item.Form with
                | Form.Constant(Constant.Bool true) -> true
                | Form.If(condition, whenTrue, _) -> always seen condition && always seen whenTrue
                | Form.Match(subject, _, branches) ->
                    plain subject && branches |> List.forall (fun branch -> always seen branch.Body)
                | Form.Lambda(_, body) -> always seen body
                | Form.Apply({ Form = Form.Global(name, _) }, arguments) when List.forall plain arguments ->
                    called seen name
                | Form.Global(name, _) -> called seen name
                | _ -> false
            and called seen name =
                not (Set.contains name seen)
                && (match Map.tryFind name definitions with
                    | Some predicate -> always (Set.add name seen) predicate.Body
                    | None -> false)
            let always = always Set.empty
            let eligibility = eligibility |> Option.filter (always >> not)
            let requires =
                match List.filter (always >> not) guards with
                | [] -> truth obligation.Body.Site
                | kept -> List.reduceBack (conjunction obligation.Body.Site) kept
            let simplified = {
                obligation with
                    Body = {
                        obligation.Body with
                            Form =
                                Form.Lambda(
                                    parameters,
                                    expr
                                        body.Site
                                        body.Type
                                        (Form.If(
                                            requires,
                                            expr
                                                body.Site
                                                body.Type
                                                (Form.Let({ Recursive = false; Bindings = [ result ] }, ensures)),
                                            truth body.Site
                                        ))
                                )
                    }
            }
            match result.Body.Form with
            | Form.Apply({ Form = Form.Global(target, instantiation) } as head, args) when
                args.Length = parameters.Length
                && List.forall2 (fun (arg: Expr) (p: Parameter) -> arg.Form = Form.Local(p.Local, [])) args parameters
                && occurrences target obligation.Body = 1
                && not (reenters definitions obligation.Name target (set [ target; obligation.Name ]))
                ->
                match Map.tryFind target definitions with
                | Some callee ->
                    let hypothesis = { target with Name = target.Name + "$smaller" }
                    let mutable descent = None
                    let replaceCall _ numeric index _ (item: Expr) (arguments: Expr list) =
                        descent <- Some(numeric, index)
                        Form.Apply(
                            { head with Site = item.Site; Form = Form.Global(hypothesis, instantiation) },
                            arguments
                        )
                    let site = obligation.Body.Site
                    let local (p: Parameter) = expr site p.Type (Form.Local(p.Local, []))
                    let solve (rewritten: Definition) plans =
                        match descent with
                        | None -> false
                        | Some(numeric, index) ->
                            let nonNegative =
                                let kind =
                                    Type.Function(
                                        ChecksInput.intType,
                                        Type.Function(ChecksInput.intType, ChecksInput.boolType)
                                    )
                                let zero = expr site ChecksInput.intType (Form.Constant(Constant.Number(Integer 0I)))
                                apply site (expr site kind (Form.External("Elm.Kernel.Utils.ge", []))) [
                                    local parameters[index]
                                    zero
                                ]
                            let allowed =
                                [
                                    yield!
                                        eligibility
                                        |> Option.map (fun guard -> apply site guard (List.map local parameters))
                                        |> Option.toList
                                    yield requires
                                    if numeric then yield nonNegative
                                ]
                                |> List.reduceBack (conjunction site)
                            let kind =
                                Arrows.make (List.map (fun (p: Parameter) -> p.Type) parameters) ChecksInput.boolType
                            let promise =
                                let output = { Local = result.Local; Name = result.Name; Type = result.Body.Type }
                                expr
                                    site
                                    (Arrows.make
                                        (List.map (fun (p: Parameter) -> p.Type) parameters @ [ result.Body.Type ])
                                        ChecksInput.boolType)
                                    (Form.Lambda(parameters @ [ output ], ensures))
                            let contract = expr site kind (Form.Lambda(parameters, allowed)), promise
                            solveCases
                                context
                                z3
                                (definitions.Add(target, rewritten))
                                (Map.ofList [ hypothesis, [ contract ] ])
                                simplified
                                plans
                    induct context callee target replaceCall solve
                    |> Option.map (fun basis ->
                        let name = String.concat "." (target.Module.Name @ [ target.Name ])
                        $"induction over the recursive calls of {name}, assuming its promise for smaller arguments; {basis}")
                | None -> None
            | _ -> None
    | _ -> None
