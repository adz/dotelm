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

/// Input slots for one plan: values of the inducted type, and of any type already being built, are opaque.
type private Slots(types: Map<GlobalName, TypeDefinition>, inducted: Type) =
    let slots = ResizeArray<bool>()
    let mutable parts = 0
    member _.Bits = slots.ToArray()
    member _.Slot bit =
        slots.Add bit
        slots.Count - 1
    member this.Input active kind : ChecksInput.Shape =
        parts <- parts + 1
        if parts > 256 then raise Unsupported
        let form =
            if kind = ChecksInput.intType then ChecksInput.Whole(this.Slot false)
            elif kind = ChecksInput.boolType then ChecksInput.Bit(this.Slot true)
            elif kind = inducted || Set.contains kind active then ChecksInput.Text(this.Slot false)
            else this.Composite (Set.add kind active) kind
        { Type = kind; Form = form }
    member private this.Composite active kind =
        match kind with
        | Type.Unit -> ChecksInput.Unit
        | Type.Tuple items -> ChecksInput.Tuple(List.map (this.Input active) items)
        | Type.Record(fields, None) ->
            ChecksInput.Record(fields |> Map.toList |> List.map (fun (label, kind) -> label, this.Input active kind))
        | Type.Named(name, _) when
            Language.primitive name |> Option.exists (fun p -> p = Primitive.String || p = Primitive.List)
            ->
            ChecksInput.Text(this.Slot false)
        | Type.Named(name, given) ->
            match Map.tryFind name types with
            | Some definition when not definition.Cases.IsEmpty ->
                let instantiate = Types.instantiate definition.Parameters given
                let choices =
                    definition.Cases
                    |> List.map (fun (ctor, fields) ->
                        ({
                            Type = kind
                            Form = ChecksInput.Case(ctor, given, List.map (instantiate >> this.Input active) fields)
                        }
                        : ChecksInput.Shape))
                let rec choose (choices: ChecksInput.Shape list) =
                    match choices with
                    | [ one ] -> one.Form
                    | first :: rest -> ChecksInput.Select(this.Slot true, first, { Type = kind; Form = choose rest })
                    | _ -> raise Unsupported
                choose choices
            | _ -> raise Unsupported
        | _ -> raise Unsupported

/// The inducted argument in one case: empty, a first element and an opaque rest, or one constructor whose
/// recursive fields are opaque.
let private caseShape
    (types: Map<GlobalName, TypeDefinition>)
    (slots: Slots)
    (kind: Type)
    alternative
    : ChecksInput.Shape =
    match alternative, kind with
    | Some None, _ -> { Type = kind; Form = ChecksInput.Nil }
    | Some(Some None), Type.Named(_, [ element ]) ->
        let rest: ChecksInput.Shape = { Type = kind; Form = ChecksInput.Text(slots.Slot false) }
        { Type = kind; Form = ChecksInput.Cons(slots.Input Set.empty element, rest) }
    | Some(Some(Some(ctor: Constructor, fields))), Type.Named(_, given) ->
        let instantiate = Types.instantiate types[ctor.Type].Parameters given
        { Type = kind; Form = ChecksInput.Case(ctor, given, List.map (instantiate >> slots.Input Set.empty) fields) }
    | _ -> raise Unsupported

/// One plan per case of argument `index`: for a list, empty or a first element and an opaque rest; for a custom
/// type, each constructor with opaque recursive fields; for Int induction, one plan of any value.
let private casePlans (types: Map<GlobalName, TypeDefinition>) (parameters: Parameter list) index numeric =
    let parameter = parameters[index]
    let alternatives =
        if numeric then
            [ None ]
        else
            match parameter.Type with
            | Type.Named(name, _) when Language.primitive name = Some Primitive.List -> [ Some None; Some(Some None) ]
            | Type.Named(name, _) -> types[name].Cases |> List.map (fun case -> Some(Some(Some case)))
            | _ -> raise Unsupported
    if alternatives.Length > 16 then raise Unsupported
    alternatives
    |> List.map (fun alternative ->
        let slots = Slots(types, parameter.Type)
        let arguments =
            parameters
            |> List.mapi (fun i p ->
                if i <> index || numeric then
                    slots.Input Set.empty p.Type
                else
                    caseShape types slots p.Type alternative)
        ({ Arguments = arguments; Bits = slots.Bits; Bounded = false; Sizes = [||] }: ChecksInput.Plan))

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
                        let plans = casePlans types parameters index numeric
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
let private isComparison (name: GlobalName) =
    name.Module.Name = [ "Basics" ]
    && List.contains name.Name [ "lt"; "le"; "gt"; "ge"; "eq"; "neq"; "not"; "and"; "or" ]

let private isPlain (item: Expr) =
    match item.Form with
    | Form.Local _
    | Form.Constant(Constant.Bool _)
    | Form.Constant(Constant.Number(Integer _)) -> true
    | _ -> false

/// Whether a predicate's body stays within what a fact may do (see `facts`). `callee` vouches for another function
/// it calls; each call of itself adds the parameter positions where it passes a part of that same parameter.
let private factBody callee (name: GlobalName) (parameters: Parameter list) (descents: ResizeArray<Set<int>>) body =
    let scalar (item: Expr) = item.Type = ChecksInput.intType || item.Type = ChecksInput.boolType
    let shrinking parts (args: Expr list) =
        args
        |> List.indexed
        |> List.choose (fun (index, arg) ->
            match arg.Form with
            | Form.Local(local, _) when Map.tryFind local parts = Some index -> Some index
            | _ -> None)
        |> Set.ofList
    let rec walk (parts: Map<Local, int>) (item: Expr) =
        match item.Form with
        | Form.Constant(Constant.Bool _)
        | Form.Constant(Constant.Number(Integer _))
        | Form.Local _ -> true
        | Form.If(condition, yes, no) -> walk parts condition && walk parts yes && walk parts no
        | Form.Match({ Form = Form.Local(subject, _) }, _, branches) ->
            let origin =
                match List.tryFindIndex (fun (p: Parameter) -> p.Local = subject) parameters with
                | Some index -> Some index
                | None -> Map.tryFind subject parts
            let within (branch: Branch) =
                match origin with
                | Some index -> branch.Parameters |> List.fold (fun parts p -> Map.add p.Local index parts) parts
                | None -> parts
            branches |> List.forall (fun branch -> walk (within branch) branch.Body)
        | Form.Apply({ Form = Form.Global(other, _) }, args) when isComparison other ->
            List.forall (fun arg -> scalar arg && (isPlain arg || walk parts arg)) args
        | Form.Apply({ Form = Form.Global(other, _) }, args) when other = name ->
            args.Length = parameters.Length
            && List.forall isPlain args
            && (descents.Add(shrinking parts args)
                true)
        | Form.Apply({ Form = Form.Global(other, _) }, args) -> List.forall isPlain args && callee other
        | _ -> false
    walk Map.empty body

/// The Bool functions that are total and never fault, so an unknown but consistent answer stands for their call on
/// a value that is not modelled: each is a Lambda over a Match on its parameters' parts, If, Bool and Int constants,
/// comparisons of Ints or Bools (never faulting, unlike Float or function equality), and calls of such functions
/// whose arguments are plain values; its calls of itself all take a part of one fixed parameter there, so it ends.
/// Only those that call themselves are returned: any other one is evaluated as written, so a rule and the
/// recursive predicate it names stay one fact.
let facts (definitions: Map<GlobalName, Definition>) =
    let recursive = System.Collections.Generic.HashSet<GlobalName>()
    let rec qualifies (accepted: Set<GlobalName>) (visiting: Set<GlobalName>) (name: GlobalName) =
        match Map.tryFind name definitions with
        | _ when visiting.Contains name -> false
        | Some { Body = { Form = Form.Lambda(parameters, body) } } when body.Type = ChecksInput.boolType ->
            let descents = ResizeArray()
            let callee other = accepted.Contains other || qualifies accepted (visiting.Add name) other
            let ends =
                factBody callee name parameters descents body
                && (descents.Count = 0 || not (Set.isEmpty (Set.intersectMany descents)))
            if ends && descents.Count > 0 then recursive.Add name |> ignore
            ends
        | _ -> false
    definitions
    |> Map.fold
        (fun accepted name _ -> if qualifies accepted Set.empty name then Set.add name accepted else accepted)
        Set.empty
    |> Set.filter recursive.Contains

/// How the cases of an induction came out: all hold, one breaks (z3 found a case, maybe unreachable, where the step
/// fails), or neither was settled.
[<RequireQualifiedAccess>]
type private Step =
    | Holds
    | Breaks
    | Undecided

let private solveCases
    (context: ChecksTranslate.Context)
    (z3: ChecksZ3.Z3)
    definitions
    contracts
    (obligation: Definition)
    plans
    =
    let context = {
        context with
            Definitions = definitions
            Types = Map.empty
            InputRules = Map.empty
            Contracts = contracts
            Facts = facts definitions
    }
    let started = System.Environment.TickCount64
    let rec each plans =
        match plans with
        | [] -> Step.Holds
        | plan :: rest ->
            let remaining = 2000L - (System.Environment.TickCount64 - started)
            if remaining <= 0L then
                Step.Undecided
            else
                let limit = min z3.Timeout (max 1 (int remaining / 2))
                match ChecksZ3.solve context { z3 with Timeout = limit } obligation plan with
                | ChecksOutcome.Valid -> each rest
                | ChecksOutcome.Counterexample _ -> Step.Breaks
                | ChecksOutcome.Incomplete _ -> Step.Undecided
    each plans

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
            solveCases context z3 (definitions.Add(root.Name, rewritten)) Map.empty rewritten plans = Step.Holds)
    | _ -> None

let private occurrences target (item: Expr) =
    let rec count (item: Expr) =
        let own =
            match item.Form with
            | Form.Global(name, _) when name = target -> 1
            | _ -> 0
        own + (Exprs.children item.Form |> List.sumBy count)
    count item

/// An obligation `\args -> if g1 then (if g2 then ... let result = f args in ensures) else True`: its guards,
/// outermost first, the binding of the call's result, and the promise.
type private Obligation = { Parameters: Parameter list; Guards: Expr list; Result: Binding; Ensures: Expr }

/// Rebuilds a form from new children, given in the order `Exprs.children` lists them.
let private withChildren (form: Form) (items: Expr list) =
    match form, items with
    | (Form.Constant _ | Form.Local _ | Form.Global _ | Form.External _ | Form.Constructor _), _ -> form
    | Form.Tuple _, _ -> Form.Tuple items
    | Form.List _, _ -> Form.List items
    | Form.Record fields, _ -> Form.Record(List.map2 (fun (name, _) item -> name, item) fields items)
    | Form.Update(_, fields), target :: rest ->
        Form.Update(target, List.map2 (fun (name, _) item -> name, item) fields rest)
    | Form.Part(_, step), [ target ] -> Form.Part(target, step)
    | Form.Lambda(parameters, _), [ body ] -> Form.Lambda(parameters, body)
    | Form.Apply _, head :: rest -> Form.Apply(head, rest)
    | Form.Negate _, [ item ] -> Form.Negate item
    | Form.If _, [ condition; yes; no ] -> Form.If(condition, yes, no)
    | Form.Let(group, _), _ ->
        let bodies, body = List.splitAt group.Bindings.Length items
        Form.Let(
            { group with Bindings = List.map2 (fun (b: Binding) e -> { b with Body = e }) group.Bindings bodies },
            List.head body
        )
    | Form.Match(_, tree, branches), subject :: rest ->
        Form.Match(subject, tree, List.map2 (fun (b: Branch) e -> { b with Body = e }) branches rest)
    | _ -> failwith "withChildren: the children do not fit the form"

/// A type rule's obligation names the function's result directly (`rule (f x y)`), where an ensures binds it first:
/// the one call of a function on exactly the obligation's parameters becomes a `result` binding.
let private boundResult (parameters: Parameter list) (conclusion: Expr) =
    let onParameters (item: Expr) =
        match item.Form with
        | Form.Apply({ Form = Form.Global _ }, args) ->
            args.Length = parameters.Length
            && List.forall2 (fun (arg: Expr) (p: Parameter) -> arg.Form = Form.Local(p.Local, [])) args parameters
        | _ -> false
    let rec calls (item: Expr) =
        (if onParameters item then [ item ] else []) @ List.collect calls (Exprs.children item.Form)
    match calls conclusion with
    | [ call ] ->
        let result = { Local = 3900000; Name = "result"; Quantified = []; Body = call }
        let rec replace (item: Expr) =
            if onParameters item then
                { item with Form = Form.Local(result.Local, []) }
            else
                { item with Form = withChildren item.Form (List.map replace (Exprs.children item.Form)) }
        Some(result, replace conclusion)
    | _ -> None

let private peel (obligation: Definition) =
    let rec inward parameters guards (item: Expr) =
        match item.Form with
        | Form.If(condition, rest, { Form = Form.Constant(Constant.Bool true) }) ->
            inward parameters (condition :: guards) rest
        | Form.Let({ Recursive = false; Bindings = [ result ] }, ensures) when not guards.IsEmpty ->
            Some(List.rev guards, result, ensures)
        | _ when not guards.IsEmpty ->
            boundResult parameters item |> Option.map (fun (result, ensures) -> List.rev guards, result, ensures)
        | _ -> None
    match obligation.Body.Form with
    | Form.Lambda(parameters, body) ->
        inward parameters [] body
        |> Option.map (fun (guards, result, ensures) -> {
            Parameters = parameters
            Guards = guards
            Result = result
            Ensures = ensures
        })
    | _ -> None

/// True for every value and never faults: constants, conditions that are themselves always true, and matches or
/// predicate calls on plain locals and their parts. Such a guard says nothing about a smaller argument, and an
/// opaque one cannot be taken apart, so induction leaves it out. A predicate's answer is remembered; one that is
/// still being examined (a cycle) counts as not always true.
let private always (definitions: Map<GlobalName, Definition>) =
    let known = Dictionary<GlobalName, bool>()
    let rec plain (item: Expr) =
        match item.Form with
        | Form.Local _ -> true
        | Form.Part(target, _) -> plain target
        | _ -> false
    let rec holds (item: Expr) =
        match item.Form with
        | Form.Constant(Constant.Bool true) -> true
        | Form.If(condition, whenTrue, _) -> holds condition && holds whenTrue
        | Form.Match(subject, _, branches) -> plain subject && branches |> List.forall (fun branch -> holds branch.Body)
        | Form.Lambda(_, body) -> holds body
        | Form.Apply({ Form = Form.Global(name, _) }, arguments) when List.forall plain arguments -> called name
        | Form.Global(name, _) -> called name
        | _ -> false
    and called name =
        match known.TryGetValue name with
        | true, answer -> answer
        | _ ->
            known[name] <- false
            let answer =
                match Map.tryFind name definitions with
                | Some predicate -> holds predicate.Body
                | None -> false
            known[name] <- answer
            answer
    holds

/// Every Bool part of `item` that is always true, replaced by True.
let private settle (always: Expr -> bool) =
    let rec go (item: Expr) =
        if item.Type = ChecksInput.boolType && always item then
            { item with Form = Form.Constant(Constant.Bool true) }
        else
            let form =
                match item.Form with
                | Form.Constant _
                | Form.Local _
                | Form.Global _
                | Form.External _
                | Form.Constructor _ -> item.Form
                | Form.Tuple items -> Form.Tuple(List.map go items)
                | Form.List items -> Form.List(List.map go items)
                | Form.Record fields -> Form.Record(fields |> List.map (fun (label, value) -> label, go value))
                | Form.Update(target, fields) ->
                    Form.Update(go target, fields |> List.map (fun (label, value) -> label, go value))
                | Form.Part(target, step) -> Form.Part(go target, step)
                | Form.Lambda(parameters, body) -> Form.Lambda(parameters, go body)
                | Form.Apply(head, items) -> Form.Apply(go head, List.map go items)
                | Form.Negate target -> Form.Negate(go target)
                | Form.If(condition, whenTrue, whenFalse) -> Form.If(go condition, go whenTrue, go whenFalse)
                | Form.Let(group, body) ->
                    let bindings = group.Bindings |> List.map (fun binding -> { binding with Body = go binding.Body })
                    Form.Let({ group with Bindings = bindings }, go body)
                | Form.Match(subject, tree, branches) ->
                    Form.Match(
                        go subject,
                        tree,
                        branches |> List.map (fun branch -> { branch with Body = go branch.Body })
                    )
            { item with Form = form }
    go

/// The obligation again, without the guards that always hold: `requires` is what is left of them.
let private rebuilt (obligation: Definition) (parts: Obligation) requires =
    let body =
        match obligation.Body.Form with
        | Form.Lambda(_, body) -> body
        | _ -> obligation.Body
    let binding = expr body.Site body.Type (Form.Let({ Recursive = false; Bindings = [ parts.Result ] }, parts.Ensures))
    let guarded = expr body.Site body.Type (Form.If(requires, binding, truth body.Site))
    { obligation with Body = { obligation.Body with Form = Form.Lambda(parts.Parameters, guarded) } }

/// The contract of the induction hypothesis: for arguments that meet the obligation's assumptions, its requires and,
/// for Int induction, non-negativity of the inducted argument, the result keeps the promise.
let private hypothesis site (parts: Obligation) eligibility requires numeric index =
    let local (p: Parameter) = expr site p.Type (Form.Local(p.Local, []))
    let types = parts.Parameters |> List.map (fun (p: Parameter) -> p.Type)
    let nonNegative =
        let kind = Type.Function(ChecksInput.intType, Type.Function(ChecksInput.intType, ChecksInput.boolType))
        let zero = expr site ChecksInput.intType (Form.Constant(Constant.Number(Integer 0I)))
        apply site (expr site kind (Form.External("Elm.Kernel.Utils.ge", []))) [ local parts.Parameters[index]; zero ]
    let allowed =
        [
            yield!
                eligibility
                |> Option.map (fun guard -> apply site guard (List.map local parts.Parameters))
                |> Option.toList
            yield requires
            if numeric then yield nonNegative
        ]
        |> List.reduceBack (conjunction site)
    let output = { Local = parts.Result.Local; Name = parts.Result.Name; Type = parts.Result.Body.Type }
    let promiseType = Arrows.make (types @ [ parts.Result.Body.Type ]) ChecksInput.boolType
    expr site (Arrows.make types ChecksInput.boolType) (Form.Lambda(parts.Parameters, allowed)),
    expr site promiseType (Form.Lambda(parts.Parameters @ [ output ], parts.Ensures))

/// The function an obligation proves something about, when it calls it once, on its own parameters, and nothing
/// else it reaches calls it again.
let private calledOnce definitions (obligation: Definition) (parts: Obligation) =
    match parts.Result.Body.Form with
    | Form.Apply({ Form = Form.Global(target, instantiation) } as head, args) when
        args.Length = parts.Parameters.Length
        && List.forall2 (fun (arg: Expr) (p: Parameter) -> arg.Form = Form.Local(p.Local, [])) args parts.Parameters
        && occurrences target obligation.Body = 1
        && not (reenters definitions obligation.Name target (set [ target; obligation.Name ]))
        ->
        Map.tryFind target definitions |> Option.map (fun callee -> callee, head, instantiation)
    | _ -> None

/// What induction over a recursive function's calls found.
[<RequireQualifiedAccess>]
type Induction =
    | Proved of basis: string
    /// The step fails in some case, though that case may be unreachable: the reason it stays unproved.
    | Breaks of note: string

/// The `ensures` obligation of a recursive function f: f is unfolded once, and each of its recursive calls on a
/// strictly smaller argument becomes a fresh value that keeps the same promise, provided that call meets f's
/// requires and the obligation's assumptions (otherwise it faults, and nothing is proved). The promise is never
/// assumed for an argument that is not smaller.
let proveRecursive (context: ChecksTranslate.Context) z3 (eligibility: Expr option) (obligation: Definition) =
    let definitions = context.Definitions
    let always = always definitions
    match
        peel obligation
        |> Option.bind (fun parts -> calledOnce definitions obligation parts |> Option.map (fun c -> parts, c))
    with
    | None -> None
    | Some(parts, (callee, head, instantiation)) ->
        let site = obligation.Body.Site
        let eligibility = eligibility |> Option.filter (always >> not)
        let requires =
            match List.filter (always >> not) parts.Guards with
            | [] -> truth site
            | kept -> List.reduceBack (conjunction site) kept
        let smaller = { callee.Name with Name = callee.Name.Name + "$smaller" }
        let mutable descent = None
        let mutable breaks = false
        let replaceCall _ numeric index _ (item: Expr) (arguments: Expr list) =
            descent <- Some(numeric, index)
            Form.Apply({ head with Site = item.Site; Form = Form.Global(smaller, instantiation) }, arguments)
        let solve (rewritten: Definition) plans =
            match descent with
            | None -> false
            | Some(numeric, index) ->
                let contract = hypothesis site parts eligibility requires numeric index
                let program = definitions.Add(callee.Name, rewritten)
                let step =
                    solveCases
                        context
                        z3
                        program
                        (Map.ofList [ smaller, [ contract ] ])
                        (rebuilt obligation parts requires)
                        plans
                if step = Step.Breaks then breaks <- true
                step = Step.Holds
        let name = String.concat "." (callee.Name.Module.Name @ [ callee.Name.Name ])
        match induct context callee callee.Name replaceCall solve with
        | Some basis ->
            Some(
                Induction.Proved(
                    $"induction over the recursive calls of {name}, assuming its promise for smaller arguments; "
                    + basis
                )
            )
        | None when breaks ->
            Some(
                Induction.Breaks(
                    $"induction over the recursive calls of {name} does not go through: a case can break the promise "
                    + "even when the smaller calls keep it, for example by overflowing or through a fact about the "
                    + "result that no promise states; add a bound (such as a maximum depth in the type's rule) or a "
                    + "stronger promise"
                )
            )
        | None -> None

/// A check over a list or a recursive custom type that never looks past the first level of that argument: its
/// cases (empty, or a first element and an opaque rest; each constructor with opaque recursive fields) cover every
/// value, because inspecting or comparing an opaque part is never modelled and so cannot prove anything.
let proveByCases (context: ChecksTranslate.Context) z3 (root: Definition) =
    let rec mentions name kind =
        match kind with
        | Type.Named(other, given) -> other = name || List.exists (mentions name) given
        | Type.Function(argument, result) -> mentions name argument || mentions name result
        | Type.Tuple items -> List.exists (mentions name) items
        | Type.Record(fields, _) -> fields |> Map.exists (fun _ field -> mentions name field)
        | Type.Variable _
        | Type.Unit
        | Type.Poison _ -> false
    let recursive kind =
        match kind with
        | Type.Named(name, _) when Language.primitive name = Some Primitive.List -> true
        | Type.Named(name, _) ->
            context.Types
            |> Map.tryFind name
            |> Option.exists (fun definition ->
                definition.Cases |> List.exists (fun (_, fields) -> List.exists (mentions name) fields))
        | _ -> false
    match root.Body.Form with
    | Form.Lambda(parameters, body) when body.Type = ChecksInput.boolType ->
        parameters
        |> List.indexed
        |> List.truncate 8
        |> List.tryPick (fun (index, parameter) ->
            if not (recursive parameter.Type) then
                None
            else
                try
                    let plans = casePlans context.Types parameters index false
                    // Checks that hold for every value (input-rule walks over elements without rules) would take the
                    // opaque rest apart; they are True, so they are replaced first.
                    let settled = settle (always context.Definitions)
                    let program =
                        (context.Definitions, reachable context.Definitions root.Name)
                        ||> Seq.fold (fun program name ->
                            match Map.tryFind name program with
                            | Some(definition: Definition) ->
                                program.Add(name, { definition with Body = settled definition.Body })
                            | None -> program)
                    if solveCases context z3 program Map.empty program[root.Name] plans = Step.Holds then
                        let basis = "whose deeper parts it never inspects; checked 64-bit arithmetic"
                        Some $"cases of argument {parameter.Name}, {basis}"
                    else
                        None
                with Unsupported ->
                    None)
    | _ -> None
