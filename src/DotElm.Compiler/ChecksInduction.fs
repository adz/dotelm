/// Solver-only induction steps. Their models are never replay witnesses: a step need not be reachable.
module internal DotElm.Compiler.ChecksInduction

open DotElm.Programs
open System.Collections.Generic
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

exception private Unsupported

let private truth site : Expr = { Site = site; Type = ChecksInput.boolType; Form = Form.Constant(Constant.Bool true) }
let private expr site kind form : Expr = { Site = site; Type = kind; Form = form }

let private conjunction site a b =
    expr site ChecksInput.boolType (Form.If(a, b, expr site ChecksInput.boolType (Form.Constant(Constant.Bool false))))

let private apply site (head: Expr) args =
    let kinds, result = Arrows.split head.Type
    if List.length args > kinds.Length then raise Unsupported
    expr site (Arrows.make (List.skip (List.length args) kinds) result) (Form.Apply(head, args))

let references (item: Expr) =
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

/// Input slots for one plan: values of the inducted type, and of any type already being built, are opaque. A list is
/// opaque too or, when `opened`, either empty or a first element and an opaque rest.
type private Slots(types: Map<GlobalName, TypeDefinition>, inducted: Type option, opened: bool) =
    let slots = ResizeArray<bool>()
    let mutable parts = 0
    let mutable looked = false
    member _.Bits = slots.ToArray()
    /// Whether anything was taken as its first level only.
    member _.Looked = looked
    member _.Slot bit =
        slots.Add bit
        slots.Count - 1
    member this.Input active kind : ChecksInput.Shape =
        parts <- parts + 1
        if parts > 256 then raise Unsupported
        let form =
            if kind = ChecksInput.intType then
                ChecksInput.Whole(this.Slot false)
            elif kind = ChecksInput.boolType then
                ChecksInput.Bit(this.Slot true)
            elif Some kind = inducted || Set.contains kind active then
                looked <- true
                ChecksInput.Text(this.Slot false)
            else
                this.Composite (Set.add kind active) kind
        { Type = kind; Form = form }
    member private this.Composite active kind =
        match kind with
        | Type.Unit -> ChecksInput.Unit
        | Type.Tuple items -> ChecksInput.Tuple(List.map (this.Input active) items)
        | Type.Record(fields, None) ->
            ChecksInput.Record(fields |> Map.toList |> List.map (fun (label, kind) -> label, this.Input active kind))
        | Type.Named(name, [ element ]) when opened && Language.primitive name = Some Primitive.List ->
            looked <- true
            let some = this.Slot true
            let rest: ChecksInput.Shape = { Type = kind; Form = ChecksInput.Text(this.Slot false) }
            let filled = ChecksInput.Cons(this.Input active element, rest)
            ChecksInput.Select(some, { Type = kind; Form = ChecksInput.Nil }, { Type = kind; Form = filled })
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
        let slots = Slots(types, Some parameter.Type, false)
        let arguments =
            parameters
            |> List.mapi (fun i p ->
                if i <> index || numeric then
                    slots.Input Set.empty p.Type
                else
                    caseShape types slots p.Type alternative)
        ({ Arguments = arguments; Bits = slots.Bits; Bounded = false; Sizes = [||] }: ChecksInput.Plan))

/// One plan of every argument, with lists and recursive types looked into to their first level wherever they are.
let private openedPlan types (parameters: Parameter list) : ChecksInput.Plan =
    let slots = Slots(types, None, true)
    let arguments = parameters |> List.map (fun parameter -> slots.Input Set.empty parameter.Type)
    // Without any, this is the question that was asked before.
    if not slots.Looked then raise Unsupported
    { Arguments = arguments; Bits = slots.Bits; Bounded = false; Sizes = [||] }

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

/// Whether a branch only ever binds this local to a part of what is matched, and not to the whole of it.
let private isPartIn tree index (branch: Branch) (parameter: Parameter) =
    let at = branch.Parameters |> List.findIndex (fun p -> p.Local = parameter.Local)
    let rec holds =
        function
        | Tree.Leaf(found, places: Place list) -> found <> index || places[at] <> Place.Subject
        | Tree.Switch(_, cases, otherwise) -> List.forall (snd >> holds) cases && Option.forall holds otherwise
    holds tree

/// For each place where a function calls itself, the arguments that are there a part of the same argument.
let private selfCalls (name: GlobalName) (parameters: Parameter list) body =
    let found = ResizeArray<Set<int>>()
    // Which argument a local is, or is a part of. The second says that it is a part.
    let rec origin known (item: Expr) =
        match item.Form with
        | Form.Local(local, _) -> Map.tryFind local known
        | Form.Part(target, _) -> origin known target |> Option.map (fun (index, _) -> index, true)
        | _ -> None
    let rec walk known (item: Expr) =
        match item.Form with
        | Form.Apply({ Form = Form.Global(other, _) }, args) when other = name && args.Length = parameters.Length ->
            args
            |> List.indexed
            |> List.filter (fun (index, arg) -> origin known arg = Some(index, true))
            |> List.map fst
            |> Set.ofList
            |> found.Add
            List.iter (walk known) args
        // Used as a value, it can be called with anything.
        | Form.Global(other, _) when other = name -> found.Add Set.empty
        | Form.Match(subject, tree, branches) ->
            walk known subject
            for index, branch in List.indexed branches do
                let known =
                    match origin known subject with
                    | Some(argument, isPart) ->
                        (known, branch.Parameters)
                        ||> List.fold (fun known p ->
                            known.Add(p.Local, (argument, isPart || isPartIn tree index branch p)))
                    | None -> known
                walk known branch.Body
        | form -> List.iter (walk known) (Exprs.children form)
    walk (parameters |> List.mapi (fun index p -> p.Local, (index, false)) |> Map.ofList) body
    List.ofSeq found

/// Whether an expression always gives a value: it takes values apart and puts them together, and compares numbers. It
/// calls only functions of which `isTotal` says the same.
let rec private givesValue isTotal (item: Expr) =
    let below = List.forall (givesValue isTotal)
    let isScalar (arg: Expr) = arg.Type = ChecksInput.intType || arg.Type = ChecksInput.boolType
    match item.Form with
    | Form.Constant _
    | Form.Local _
    | Form.Constructor _ -> true
    | Form.Apply({ Form = Form.Constructor _ }, args) -> below args
    | Form.Apply({ Form = Form.Global({ Module = { Name = [ "List" ] }; Name = "cons" }, _) }, args) -> below args
    | Form.Apply({ Form = Form.Global(other, _) }, args) when isComparison other ->
        List.forall isScalar args && below args
    | Form.Apply({ Form = Form.Global(other, _) }, args) -> isTotal other args.Length && below args
    | Form.Tuple _
    | Form.List _
    | Form.Record _
    | Form.Update _
    | Form.Part _
    | Form.If _
    | Form.Match _ -> below (Exprs.children item.Form)
    | Form.Let({ Recursive = false }, _) -> below (Exprs.children item.Form)
    | _ -> false

/// The functions that call themselves only on a part of one argument, always the same one, such as one that goes along
/// a list. A call where that argument is not known can then stand for any result, the same one for the same arguments.
let walks (definitions: Map<GlobalName, Definition>) : Map<GlobalName, ChecksTranslate.Walk> =
    let argumentOf name parameters body =
        match selfCalls name parameters body with
        | [] -> None
        | calls -> calls |> Set.intersectMany |> Seq.tryHead
    let rec isTotal visiting name count =
        match Map.tryFind name definitions with
        | _ when Set.contains name visiting -> false
        | Some { Body = { Form = Form.Lambda(parameters, body) } } when parameters.Length = count ->
            let isSmallerCall = (argumentOf name parameters body).IsSome
            let isDirect = selfCalls name parameters body |> List.isEmpty
            (isSmallerCall || isDirect)
            && givesValue (fun other n -> other = name || isTotal (Set.add name visiting) other n) body
        | _ -> false
    definitions
    |> Map.toSeq
    |> Seq.choose (fun (name, definition) ->
        match definition.Body.Form with
        | Form.Lambda(parameters, body) ->
            argumentOf name parameters body
            |> Option.map (fun argument ->
                let walk: ChecksTranslate.Walk = {
                    Argument = argument
                    IsTotal = isTotal Set.empty name parameters.Length
                }
                name, walk)
        | _ -> None)
    |> Map.ofSeq

/// The types that no value of them contains again, so that a value has a known shape: one of a few cases.
let private flatTypes (types: Map<GlobalName, TypeDefinition>) =
    let rec names kind =
        match kind with
        | Type.Named(name, given) -> name :: List.collect names given
        | Type.Function(argument, result) -> names argument @ names result
        | Type.Tuple items -> List.collect names items
        | Type.Record(fields, _) -> fields |> Map.toList |> List.collect (snd >> names)
        | Type.Variable _
        | Type.Unit
        | Type.Poison _ -> []
    let inside name =
        match Map.tryFind name types with
        | Some definition -> definition.Cases |> List.collect (snd >> List.collect names)
        | None -> []
    let rec reached seen pending =
        match pending with
        | [] -> seen
        | name :: rest when Set.contains name seen -> reached seen rest
        | name :: rest -> reached (Set.add name seen) (inside name @ rest)
    types |> Map.filter (fun name _ -> not ((reached Set.empty (inside name)).Contains name))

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
    types
    definitions
    contracts
    (obligation: Definition)
    plans
    =
    let context = {
        context with
            Definitions = definitions
            Types = types
            InputRules = Map.empty
            // What other functions are already proved to promise, and what is assumed of the smaller calls.
            Contracts = Map.fold (fun all name conditions -> Map.add name conditions all) context.Contracts contracts
            Facts = facts definitions
            Walks = walks definitions
            IsStep = true
    }
    // Each question has a budget of work, so that a busy computer does not change the answer. The time that has passed
    // only ends a long row of them.
    let started = context.Clock()
    let quick = z3.Timeout < 1000
    let longest = if quick then 2000L else int64 (2000. * Used.patience)
    let rec each plans =
        match plans with
        | [] -> Step.Holds
        | plan :: rest ->
            let remaining = longest - (context.Clock() - started)
            if remaining <= 0L then
                Step.Undecided
            else
                let limit = min z3.Timeout (if quick then max 1 (int remaining / 2) else 1000)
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
            let program = definitions.Add(root.Name, rewritten)
            solveCases context z3 Map.empty program Map.empty rewritten plans = Step.Holds)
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

/// A type rule's obligation or a check names a function's result directly (`rule (f x y)`), where an ensures binds
/// it first: the one call, with a result that is not a Bool, of a function on distinct parameters of the obligation
/// becomes a `result` binding.
let private boundResult (parameters: Parameter list) (conclusion: Expr) =
    let onParameters (item: Expr) =
        match item.Form with
        | Form.Apply({ Form = Form.Global _ }, args) when item.Type <> ChecksInput.boolType ->
            let locals =
                args
                |> List.choose (fun (arg: Expr) ->
                    match arg.Form with
                    | Form.Local(local, []) when List.exists (fun (p: Parameter) -> p.Local = local) parameters ->
                        Some local
                    | _ -> None)
            locals.Length = args.Length && (List.distinct locals).Length = locals.Length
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
                { item with Form = Exprs.withChildren item.Form (List.map replace (Exprs.children item.Form)) }
        Some(result, replace conclusion)
    | _ -> None

let private peel (obligation: Definition) =
    let rec inward parameters guards (item: Expr) =
        match item.Form with
        | Form.If(condition, rest, { Form = Form.Constant(Constant.Bool true) }) ->
            inward parameters (condition :: guards) rest
        | Form.Let({ Recursive = false; Bindings = [ result ] }, ensures) when not guards.IsEmpty ->
            Some(List.rev guards, result, ensures)
        | _ -> boundResult parameters item |> Option.map (fun (result, ensures) -> List.rev guards, result, ensures)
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
let private hypothesis site (parts: Obligation) (original: Parameter list) eligibility requires numeric index =
    let local (p: Parameter) = expr site p.Type (Form.Local(p.Local, []))
    let types = parts.Parameters |> List.map (fun (p: Parameter) -> p.Type)
    let nonNegative =
        let kind = Type.Function(ChecksInput.intType, Type.Function(ChecksInput.intType, ChecksInput.boolType))
        let zero = expr site ChecksInput.intType (Form.Constant(Constant.Number(Integer 0I)))
        apply site (expr site kind (Form.External("Elm.Kernel.Utils.ge", []))) [ local parts.Parameters[index]; zero ]
    let allowed =
        [
            yield! eligibility |> Option.map (fun guard -> apply site guard (List.map local original)) |> Option.toList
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

/// A call of a recursive function on some of the obligation's parameters, each once, the others staying fixed (a
/// bound b in `not (below b t) || below b (insert k t)`). The function gets the fixed ones as extra leading
/// parameters that its recursive calls pass on unchanged, so its promise for smaller arguments holds for the same
/// fixed values; the obligation's parameters are put in the same order.
let private calledWithFixed definitions (obligation: Definition) (parts: Obligation) =
    match parts.Result.Body.Form with
    | Form.Apply({ Form = Form.Global(target, instantiation) } as head, args) when
        occurrences target obligation.Body = 1
        && not (reenters definitions obligation.Name target (set [ target; obligation.Name ]))
        ->
        let position (arg: Expr) =
            match arg.Form with
            | Form.Local(local, []) -> List.tryFind (fun (p: Parameter) -> p.Local = local) parts.Parameters
            | _ -> None
        let given = List.choose position args
        match Map.tryFind target definitions with
        | Some({ Body = { Form = Form.Lambda(calleeParameters, body) } } as callee) when
            given.Length = args.Length
            && args.Length = calleeParameters.Length
            && (List.distinct given).Length = given.Length
            && given <> parts.Parameters
            ->
            let fixedParameters = parts.Parameters |> List.filter (fun p -> not (List.contains p given))
            let site = obligation.Body.Site
            let fresh = fixedParameters |> List.mapi (fun index (p: Parameter) -> { p with Local = 3950000 + index })
            let locals (ps: Parameter list) = ps |> List.map (fun p -> expr site p.Type (Form.Local(p.Local, [])))
            let extended (kind: Type) = Arrows.make (List.map (fun (p: Parameter) -> p.Type) fixedParameters) kind
            let rec passOn (item: Expr) =
                match item.Form with
                | Form.Apply({ Form = Form.Global(name, _) } as callHead, callArgs) when
                    name = target && callArgs.Length = calleeParameters.Length
                    ->
                    let callHead = { callHead with Type = extended callHead.Type }
                    { item with Form = Form.Apply(callHead, locals fresh @ List.map passOn callArgs) }
                | form -> { item with Form = Exprs.withChildren form (List.map passOn (Exprs.children form)) }
            let name = { target with Name = target.Name + "$fixed" }
            let widened = {
                callee with
                    Name = name
                    Body = {
                        callee.Body with
                            Type = extended callee.Body.Type
                            Form = Form.Lambda(fresh @ calleeParameters, passOn body)
                    }
            }
            let head = { head with Type = extended head.Type; Form = Form.Global(name, instantiation) }
            let call = { parts.Result.Body with Form = Form.Apply(head, locals fixedParameters @ args) }
            let parts = { parts with Parameters = fixedParameters @ given; Result = { parts.Result with Body = call } }
            Some(widened, target, head, instantiation, parts)
        | _ -> None
    | _ -> None

/// A check that a function f keeps a fact about its result for every value of its other parameters, such as
/// `not (below b t && k < b) || below b (insert k t)`, read as a lemma about f: used when a proof applies the fact
/// to an opaque result of f, with b read from that application. Only a proved check is offered as one.
/// A lemma as one function of the check's parameters and the result: its assumptions imply what it says.
let private lemmaBody site (eligibility: Expr option) (original: Obligation) ensures (result: Parameter) =
    let local (p: Parameter) = expr site p.Type (Form.Local(p.Local, []))
    let assumptions = [
        yield!
            eligibility
            |> Option.map (fun guard -> apply site guard (List.map local original.Parameters))
            |> Option.toList
        yield! original.Guards
    ]
    let holds =
        match assumptions with
        | [] -> ensures
        | _ ->
            let condition = List.reduceBack (conjunction site) assumptions
            expr site ChecksInput.boolType (Form.If(condition, ensures, truth site))
    let types = List.map (fun (p: Parameter) -> p.Type) original.Parameters @ [ result.Type ]
    expr site (Arrows.make types ChecksInput.boolType) (Form.Lambda(original.Parameters @ [ result ], holds))

let lemma
    (definitions: Map<GlobalName, Definition>)
    (known: Set<GlobalName>)
    (eligibility: Expr option)
    (check: Definition)
    =
    match peel check with
    | None -> None
    | Some original ->
        match calledWithFixed definitions check original with
        | None -> None
        | Some(_, target, _, _, parts) ->
            let callArguments =
                match original.Result.Body.Form with
                | Form.Apply(_, args) -> args.Length
                | _ -> 0
            let fixedParameters, given = List.splitAt (parts.Parameters.Length - callArguments) parts.Parameters
            let isLocal (p: Parameter) (item: Expr) = item.Form = Form.Local(p.Local, [])
            let rec calls (item: Expr) =
                (match item.Form with
                 | Form.Apply({ Form = Form.Global(fact, _) }, args) when known.Contains fact -> [ fact, args ]
                 | _ -> [])
                @ List.collect calls (Exprs.children item.Form)
            let result = { Local = parts.Result.Local; Name = parts.Result.Name; Type = parts.Result.Body.Type }
            let site = check.Body.Site
            calls parts.Ensures
            |> List.tryPick (fun (fact, args) ->
                let resultAt = args |> List.tryFindIndex (isLocal result)
                let fixedAt = fixedParameters |> List.map (fun p -> List.tryFindIndex (isLocal p) args)
                match resultAt with
                | Some resultAt when List.forall Option.isSome fixedAt ->
                    let order =
                        original.Parameters
                        |> List.map (fun p ->
                            match List.tryFindIndex ((=) p) fixedParameters with
                            | Some m -> Choice1Of2 m
                            | None -> Choice2Of2(List.findIndex ((=) p) given))
                    Some(
                        target,
                        ({
                            Name = check.Name
                            Order = order
                            Predicate = fact
                            ResultAt = resultAt
                            FixedAt = List.choose id fixedAt
                            Body = lemmaBody site eligibility original parts.Ensures result
                        }
                        : ChecksTranslate.Lemma)
                    )
                | _ -> None)

/// The function an obligation is about, called on all its parameters or on some of them with the others fixed.
let private called definitions obligation parts =
    match calledOnce definitions obligation parts with
    | Some(callee, head, instantiation) -> Some(callee, callee.Name, head, instantiation, parts)
    | None -> calledWithFixed definitions obligation parts

/// For an unproved obligation about a recursive function f, the lemma checks that would settle it: one per
/// self-recursive predicate it reaches that takes f's result after one or more other values (a bound), written
/// `fKeepsP b x = not (P b x) || P b (M.f x)` for the user to complete with the condition under which it holds.
let suggestLemmas (definitions: Map<GlobalName, Definition>) (obligation: Definition) =
    match peel obligation |> Option.bind (called definitions obligation) with
    | Some({ Body = { Form = Form.Lambda(calleeParameters, body) } }, target, _, _, _) ->
        let known = facts definitions
        let resultType = body.Type
        let subject = calleeParameters |> List.tryFind (fun p -> p.Type = resultType)
        let capital (text: string) = string (System.Char.ToUpperInvariant text[0]) + text.Substring 1
        let lines =
            reachable definitions obligation.Name
            |> Seq.filter known.Contains
            |> Seq.sort
            |> Seq.choose (fun name ->
                match definitions[name].Body.Form, subject with
                | Form.Lambda(parameters, _), Some subject when
                    parameters.Length >= 2 && (List.last parameters).Type = resultType
                    ->
                    let bounds = parameters |> List.take (parameters.Length - 1) |> List.map _.Name
                    let given = calleeParameters |> List.map _.Name
                    let call = String.concat " " ((String.concat "." (target.Module.Name @ [ target.Name ])) :: given)
                    let predicate = String.concat " " (name.Name :: bounds)
                    let lemmaName = target.Name + "Keeps" + capital name.Name
                    let arguments = String.concat " " (bounds @ given)
                    Some $"{lemmaName} {arguments} = not ({predicate} {subject.Name}) || {predicate} ({call})"
                | _ -> None)
            |> List.ofSeq
        match lines with
        | [] -> None
        | _ ->
            Some(
                $"State what {target.Name} keeps as checks in checks/ (proved checks are used as lemmas), adding to "
                + "each the condition under which it holds, for example: "
                + String.concat "; " lines
            )
    | _ -> None

/// What induction over a recursive function's calls found.
[<RequireQualifiedAccess>]
type Induction =
    | Proved of basis: string
    /// The step fails in some case, though that case may be unreachable: the reason it stays unproved.
    | Breaks of note: string

/// Solves the cases of a step. A result of a smaller call is first taken as a whole. Only a proof that needs to look
/// into its cases pays for them.
let private solveStep (context: ChecksTranslate.Context) z3 definitions contracts obligation plans =
    match solveCases context z3 Map.empty definitions contracts obligation plans with
    | Step.Holds -> Step.Holds
    | _ -> solveCases context z3 (flatTypes context.Types) definitions contracts obligation plans

/// The `ensures` obligation of a recursive function f: f is unfolded once, and each of its recursive calls on a
/// strictly smaller argument becomes a fresh value that keeps the same promise, provided that call meets f's
/// requires and the obligation's assumptions (otherwise it faults, and nothing is proved). The promise is never
/// assumed for an argument that is not smaller.
let proveRecursive (context: ChecksTranslate.Context) z3 (eligibility: Expr option) (obligation: Definition) =
    let definitions = context.Definitions
    let always = always definitions
    let original = peel obligation |> Option.map _.Parameters |> Option.defaultValue []
    match peel obligation |> Option.bind (called definitions obligation) with
    | None -> None
    | Some(callee, target, head, instantiation, parts) ->
        let site = obligation.Body.Site
        let eligibility = eligibility |> Option.filter (always >> not)
        let requires =
            match List.filter (always >> not) parts.Guards with
            | [] -> truth site
            | kept -> List.reduceBack (conjunction site) kept
        let smaller = { target with Name = target.Name + "$smaller" }
        let mutable descent = None
        let mutable breaks = false
        let replaceCall _ numeric index _ (item: Expr) (arguments: Expr list) =
            descent <- Some(numeric, index)
            Form.Apply({ head with Site = item.Site; Form = Form.Global(smaller, instantiation) }, arguments)
        let solve (rewritten: Definition) plans =
            match descent with
            | None -> false
            | Some(numeric, index) ->
                let contract = hypothesis site parts original eligibility requires numeric index
                let program = definitions.Add(rewritten.Name, rewritten)
                let contracts = Map.ofList [ smaller, [ contract ] ]
                let step = solveStep context z3 program contracts (rebuilt obligation parts requires) plans
                if step = Step.Breaks then breaks <- true
                step = Step.Holds
        let name = String.concat "." (target.Module.Name @ [ target.Name ])
        match induct context callee target replaceCall solve with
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
        // Checks that hold for every value (input-rule walks over elements without rules) would take the opaque rest
        // apart; they are True, so they are replaced first.
        let program =
            lazy
                (let settled = settle (always context.Definitions)
                 (context.Definitions, reachable context.Definitions root.Name)
                 ||> Seq.fold (fun program name ->
                     match Map.tryFind name program with
                     | Some(definition: Definition) ->
                         program.Add(name, { definition with Body = settled definition.Body })
                     | None -> program))
        let holds types plans =
            try
                let program = program.Value
                solveCases context z3 types program Map.empty program[root.Name] (plans ()) = Step.Holds
            with Unsupported ->
                false
        let basis = "whose deeper parts it never inspects; checked 64-bit arithmetic"
        parameters
        |> List.indexed
        |> List.truncate 8
        |> List.tryPick (fun (index, parameter) ->
            if
                recursive parameter.Type && holds Map.empty (fun () -> casePlans context.Types parameters index false)
            then
                Some $"cases of argument {parameter.Name}, {basis}"
            else
                None)
        |> Option.orElseWith (fun () ->
            if holds context.Types (fun () -> [ openedPlan context.Types parameters ]) then
                Some $"cases of its arguments and the lists in them, {basis}"
            else
                None)
    | _ -> None
