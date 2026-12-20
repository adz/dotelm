/// Solver-only induction steps. Their models are never replay witnesses: a step need not be reachable.
module internal Termacy.Elm.Compiler.ChecksInduction

open System.Collections.Generic
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

exception private Unsupported

let prove
    z3
    trusted
    reviewed
    opaque
    (types: Map<GlobalName, TypeDefinition>)
    (definitions: Map<GlobalName, Definition>)
    (eligibility: Expr option)
    (root: Definition)
    =
    let truth site : Expr =
        { Site = site
          Type = ChecksInput.boolType
          Form = Form.Constant(Constant.Bool true) }

    let expr site kind form : Expr =
        { Site = site
          Type = kind
          Form = form }

    let conjunction site a b =
        expr
            site
            ChecksInput.boolType
            (Form.If(a, b, expr site ChecksInput.boolType (Form.Constant(Constant.Bool false))))

    let apply site (head: Expr) args =
        let kinds, result = Arrows.split head.Type

        if List.length args > kinds.Length then
            raise Unsupported

        expr site (Arrows.make (List.skip (List.length args) kinds) result) (Form.Apply(head, args))

    let primary =
        function
        | Type.Named(name, _) when Language.primitive name = Some Primitive.List -> true
        | Type.Named(name, _) -> types |> Map.tryFind name |> Option.exists (fun t -> not t.Cases.IsEmpty)
        | _ -> false

    let references (item: Expr) =
        let names = HashSet<GlobalName>()

        let rec walk (item: Expr) =
            match item.Form with
            | Form.Global(name, _) -> names.Add name |> ignore
            | _ -> ()

            Exprs.children item.Form |> List.iter walk

        walk item
        names
    // A helper that calls the root again would receive the rewritten root, whose own
    // recursive call is already assumed; refuse induction rather than trust that cycle.
    let reachable =
        let seen = HashSet<GlobalName>()

        let rec collect name =
            if seen.Add name then
                match Map.tryFind name definitions with
                | Some definition ->
                    for reference in references definition.Body do
                        collect reference
                | None -> ()

        collect root.Name
        seen

    if
        reachable
        |> Seq.exists (fun name -> name <> root.Name && (references definitions[name].Body).Contains root.Name)
    then
        None
    else
        match root.Body.Form with
        | Form.Lambda(parameters, body) when body.Type = ChecksInput.boolType && not parameters.IsEmpty ->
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

                            if depth > 128 || work > 20000 then
                                raise Unsupported

                            let go = rewrite (depth + 1) env

                            let form =
                                match item.Form with
                                | Form.Apply({ Form = Form.Global(name, _) }, args) when
                                    name = root.Name && args.Length = parameters.Length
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

                                        let bindings =
                                            args
                                            |> List.map (fun arg ->
                                                { Local = freshLocal ()
                                                  Name = "smaller"
                                                  Quantified = []
                                                  Body = go arg })

                                        let values =
                                            bindings
                                            |> List.map (fun b -> expr item.Site b.Body.Type (Form.Local(b.Local, [])))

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
                                                        Type.Function(
                                                            ChecksInput.intType,
                                                            Type.Function(ChecksInput.intType, ChecksInput.boolType)
                                                        )

                                                    apply
                                                        item.Site
                                                        (expr item.Site kind (Form.External(view, [])))
                                                        [ a; b ]

                                                let zero =
                                                    expr
                                                        item.Site
                                                        ChecksInput.intType
                                                        (Form.Constant(Constant.Number(Integer 0I)))

                                                let before =
                                                    expr item.Site parameter.Type (Form.Local(parameter.Local, []))

                                                conjunction
                                                    item.Site
                                                    (compare "Elm.Kernel.Utils.ge" values[index] zero)
                                                    (conjunction
                                                        item.Site
                                                        (compare "Elm.Kernel.Utils.lt" values[index] before)
                                                        allowed)

                                        Form.Let(
                                            { Recursive = false
                                              Bindings = bindings },
                                            check
                                        )
                                | Form.Global(name, _) when name = root.Name ->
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

                                            { branch with
                                                Body = rewrite (depth + 1) scope branch.Body })

                                    Form.Match(go subject, tree, branches)
                                | Form.Constant _
                                | Form.Local _
                                | Form.Global _
                                | Form.External _
                                | Form.Constructor _ -> item.Form

                            { item with Form = form }

                        let rewritten =
                            { root with
                                Body =
                                    { root.Body with
                                        Form =
                                            Form.Lambda(parameters, rewrite 0 (Map.ofList [ parameter.Local, 0 ]) body) } }

                        if replaced = 0 || unresolved then
                            None
                        else
                            let alternatives =
                                if numeric then
                                    [ None ]
                                else
                                    match parameter.Type with
                                    | Type.Named(name, _) when Language.primitive name = Some Primitive.List ->
                                        [ Some None; Some(Some None) ]
                                    | Type.Named(name, _) ->
                                        types[name].Cases |> List.map (fun case -> Some(Some(Some case)))
                                    | _ -> raise Unsupported

                            if alternatives.Length > 16 then
                                raise Unsupported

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

                                        if parts > 256 then
                                            raise Unsupported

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
                                                    |> Option.exists (fun p ->
                                                        p = Primitive.String || p = Primitive.List)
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

                                    ({ Arguments = arguments
                                       Bits = slots.ToArray()
                                       Bounded = false
                                       Sizes = [||] }
                                    : ChecksInput.Plan))

                            let definitions = definitions.Add(root.Name, rewritten)
                            let started = System.Environment.TickCount64

                            let valid =
                                plans
                                |> List.forall (fun plan ->
                                    let remaining = 2000L - (System.Environment.TickCount64 - started)

                                    remaining > 0L
                                    && ChecksZ3.solve
                                        { z3 with
                                            Timeout = min z3.Timeout (max 1 (int remaining / 2)) }
                                        trusted
                                        reviewed
                                        opaque
                                        definitions
                                        rewritten
                                        plan = ChecksZ3.Valid)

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
