/// Turns a checked module into core. It trusts the checker and never infers anything again.
module Termacy.Elm.Compiler.Core.Lower

open System.Collections.Generic
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

/// What a name in the checked tree has become.
[<RequireQualifiedAccess>]
type private Entry =
    | Local of Core.Local
    /// A function, compiled once for every type it is used at. Uses without types are its own, inside its group.
    | General of Core.Local * quantified: int list
    /// A value with type variables. Its uses ask for the types they need, and each gets a binding of its own, evaluated once.
    | Value of Wanted
    | Top of GlobalName * quantified: int list

and private Wanted =
    {
        /// The variables that mean something where the value is bound.
        Visible: Set<int>
        Quantified: int list
        Copies: Dictionary<Type list, Core.Local>
        /// For uses at types that only exist further in. It is evaluated again for each of them.
        mutable Shared: Core.Local option
    }

type private Scope =
    { Entries: Map<BindingId, Entry>
      Types: Map<int, Type>
      Visible: Set<int> }

/// One line of a match that has not been decided yet: the tests still to pass, and what is bound so far.
type private Row =
    { Tests: (Place * Pattern<Type>) list
      Bound: Map<BindingId, Place>
      Branch: int }

type private Lowering(meanings: Meanings, interfaces: Map<ModuleId, Interface>, source: CheckedModule) =
    let home = source.Source.Id
    let sites = ResizeArray<SourceRange>()
    let externals = Dictionary<string, Scheme>()
    let mutable locals = 0
    let mutable variables = 0

    let operators = meanings.Operators

    let site range =
        sites.Add range
        sites.Count - 1

    let local () =
        locals <- locals + 1
        locals - 1

    let boolType = source.Primitives[Primitive.Bool]

    // ---- Types

    /// Nothing depends on a variable that no definition quantifies, so any type that satisfies it will do.
    let settled id =
        match source.Variables.TryGetValue id with
        | true, { RecordOnly = true } -> Type.Record(Map.empty, None)
        | true, { Constraint = Constraint.Number | Constraint.Comparable } ->
            Type.Named(source.Primitives[Primitive.Int], [])
        | true, { Constraint = Constraint.Appendable | Constraint.CompAppend } ->
            Type.Named(source.Primitives[Primitive.String], [])
        | _ -> Type.Unit

    let typeIn scope =
        Types.substitute (fun id ->
            match Map.tryFind id scope.Types with
            | Some kind -> kind
            | None -> settled id)

    /// Gives a definition's variables names of their own in core.
    let quantify scope ids : TypeVariable list * Scope =
        let quantified =
            ids
            |> List.map (fun id ->
                variables <- variables + 1

                { source.Variables[id] with
                    Id = variables - 1 })

        quantified,
        { scope with
            Types =
                List.fold2
                    (fun types id (variable: TypeVariable) -> Map.add id (Type.Variable variable.Id) types)
                    scope.Types
                    ids
                    quantified
            Visible =
                (scope.Visible, quantified)
                ||> List.fold (fun visible variable -> visible.Add variable.Id) }

    let quantifiers binding =
        match source.Quantifiers.TryGetValue binding with
        | true, ids -> ids
        | _ -> []

    let make kind range form : Expr =
        { Type = kind
          Site = site range
          Form = form }

    let like (expr: Expr) kind form : Expr =
        { Type = kind
          Site = expr.Site
          Form = form }

    // ---- Names

    let cases (owner: GlobalName) =
        let info =
            if owner.Module = home then
                Map.tryFind owner source.Types
            else
                Map.tryFind owner.Module interfaces
                |> Option.bind (fun contract -> Map.tryFind owner.Name contract.Types)

        match info with
        | Some { Shape = TypeShape.Union cases } -> cases
        | _ -> invalidOp $"the constructors of {owner.Name} are not known here"

    let constructor (info: ValueInfo) : Constructor =
        match info.Kind with
        | ValueKind.Constructor(owner, index) ->
            { Type = owner
              Index = index
              Name = info.Name.Name
              Arity = Arrows.split info.Scheme.Body |> fst |> List.length }
        | other -> invalidOp $"{other} is not a constructor"

    /// An external that has already had what its module gives it.
    let given' (gift: Gift) view kind range : Expr =
        // The types all say what one another are, and are known once they are made equal.
        let found = Dictionary<int, Type>()
        let mutable next = System.Int32.MaxValue

        let fresh (variables: TypeVariable list) =
            variables
            |> List.map (fun variable ->
                next <- next - 1
                variable.Id, Type.Variable next)

        let instance given body =
            let given = Map.ofList given in Types.substitute (fun id -> given[id]) body

        let rec settle kind =
            kind
            |> Types.substitute (fun id ->
                match found.TryGetValue id with
                | true, kind -> settle kind
                | _ -> Type.Variable id)

        let rec equal left right =
            match settle left, settle right with
            | Type.Variable id, other
            | other, Type.Variable id when id > System.Int32.MaxValue / 2 ->
                if other <> Type.Variable id then
                    found[id] <- other
            | Type.Named(_, these), Type.Named(_, those)
            | Type.Tuple these, Type.Tuple those -> List.iter2 equal these those
            | Type.Function(argument, result), Type.Function(argument', result') ->
                equal argument argument'
                equal result result'
            | Type.Record(these, None), Type.Record(those, None) ->
                for KeyValue(name, kind) in these do
                    equal kind those[name]
            | _ -> ()

        let own = fresh gift.Scheme.Variables

        let functions =
            gift.Functions
            |> List.map (fun (other, name) ->
                match other with
                | Some id when id <> home ->
                    let info = interfaces[id].Values[name]
                    let given = fresh info.Scheme.Variables

                    let form types =
                        match info.Kind with
                        | ValueKind.Definition -> Form.Global(info.Name, types)
                        | other -> invalidOp $"{name} is {other}, which cannot be given"

                    form, given, instance given info.Scheme.Body
                | _ ->
                    let case =
                        source.Types
                        |> Seq.tryPick (fun entry ->
                            match entry.Value.Shape with
                            | TypeShape.Union cases ->
                                cases
                                |> List.tryFind (fun case -> case.Name.Name = name)
                                |> Option.map (fun case -> entry.Key, case)
                            | _ -> None)

                    match case with
                    | Some(owner, case) ->
                        let given = fresh case.Scheme.Variables

                        let form types =
                            Form.Constructor(
                                { Type = owner
                                  Index = case.Index
                                  Name = name
                                  Arity = case.Arguments.Length },
                                types
                            )

                        form, given, instance given case.Scheme.Body
                    | None ->
                        let binder =
                            source.Groups
                            |> List.pick (fun group ->
                                group.Bindings
                                |> List.tryPick (fun binding ->
                                    match binding.Head with
                                    | BindingHead.Function(binder, _) when binder.Name = name -> Some binder
                                    | _ -> None))

                        let scheme = source.Schemes[binder.Id]
                        let given = fresh scheme.Variables
                        (fun types -> Form.Global(binder.Global.Value, types)), given, instance given scheme.Body)

        let text = Type.Named(source.Primitives[Primitive.String], [])

        let rec fields kind =
            match kind with
            | Type.Function(Type.Record(found, None), result) ->
                Map.foldBack (fun _ field result -> Type.Function(field, result)) found (fields result)
            | Type.Function(argument, result) -> Type.Function(argument, fields result)
            | _ -> kind

        let isConstructor form =
            match form [] with
            | Form.Constructor _ -> true
            | _ -> false

        let fielded form kind =
            if isConstructor form then fields kind else kind

        let whole =
            List.foldBack
                (fun (form, _, argument) result -> Type.Function(fielded form argument, result))
                functions
                kind

        let whole = if gift.Named then Type.Function(text, whole) else whole
        equal (instance own gift.Scheme.Body) whole

        let decided kind =
            settle kind
            |> Types.substitute (fun id ->
                // Nothing depends on a type that is still open here.
                if id <= System.Int32.MaxValue / 2 then
                    Type.Variable id
                else
                    Type.Unit)

        let arguments =
            functions
            |> List.map (fun (form, given, kind) ->
                let plain = make (decided kind) range (form (given |> List.map (snd >> decided)))

                if fielded form kind = kind then
                    plain
                else
                    let parts =
                        (Arrows.split plain.Type |> fst)
                        |> List.mapi (fun index argument ->
                            let parameter name kind =
                                { Local = local ()
                                  Name = name
                                  Type = kind }

                            let use' (parameter: Parameter) =
                                make parameter.Type range (Form.Local(parameter.Local, []))

                            match argument with
                            | Type.Record(fields, None) ->
                                let parameters =
                                    fields |> Map.toList |> List.map (fun (name, kind) -> parameter name kind)

                                parameters,
                                make
                                    argument
                                    range
                                    (Form.Record(parameters |> List.map (fun item -> item.Name, use' item)))
                            | _ -> let parameter = parameter $"given{index}" argument in [ parameter ], use' parameter)

                    make
                        (fields plain.Type)
                        range
                        (Form.Lambda(
                            List.collect fst parts,
                            make (Arrows.split plain.Type |> snd) range (Form.Apply(plain, List.map snd parts))
                        )))

        let name =
            make text range (Form.Constant(Constant.String(System.String.Join(".", home.Name))))

        let head =
            make (decided whole) range (Form.External(view, own |> List.map (snd >> decided)))

        make kind range (Form.Apply(head, (if gift.Named then name :: arguments else arguments)))

    let reference scope id kind range target : Expr =
        let given =
            match source.Instantiations.TryGetValue id with
            | true, types -> List.map (typeIn scope) types
            | _ -> []

        /// Inside its own group a definition is used at its own types.
        let types quantified =
            if given.IsEmpty then
                quantified |> List.map (fun id -> typeIn scope (Type.Variable id))
            else
                given

        let make = make kind range

        match target with
        | Reference.Local binding ->
            match scope.Entries[binding] with
            | Entry.Local local -> make (Form.Local(local, []))
            | Entry.General(local, quantified) -> make (Form.Local(local, types quantified))
            | Entry.Top(name, quantified) -> make (Form.Global(name, types quantified))
            | Entry.Value wanted ->
                let types = types wanted.Quantified

                if Set.isSubset (types |> List.map Types.mentioned |> Set.unionMany) wanted.Visible then
                    match wanted.Copies.TryGetValue types with
                    | true, local -> make (Form.Local(local, []))
                    | _ ->
                        wanted.Copies[types] <- local ()
                        make (Form.Local(wanted.Copies[types], []))
                else
                    if wanted.Shared.IsNone then
                        wanted.Shared <- Some(local ())

                    make (Form.Local(wanted.Shared.Value, types))
        | Reference.Global info ->
            match info.Kind with
            | ValueKind.Definition -> make (Form.Global(info.Name, given))
            | ValueKind.External view ->
                match Map.tryFind view meanings.Gifts with
                | Some gift ->
                    externals[view] <- gift.Scheme
                    given' gift view kind range
                | None ->
                    externals[view] <- info.Scheme
                    make (Form.External(view, given))
            | ValueKind.Constructor(owner, index) when owner = boolType ->
                make (Form.Constant(Constant.Bool((index = 0))))
            | ValueKind.Constructor _ ->
                // Its scheme names variables in the order they appear, which need not be the order of the type's parameters.
                let rec result kind =
                    match kind with
                    | Type.Function(_, rest) -> result rest
                    | Type.Named(_, types) -> types
                    | other -> invalidOp $"a constructor makes {other}"

                make (Form.Constructor(constructor info, result kind))
            | ValueKind.RecordConstructor fields ->
                let parameters =
                    (Arrows.split kind |> fst)
                    |> List.truncate fields.Length
                    |> List.map2
                        (fun name kind ->
                            { Local = local ()
                              Name = name
                              Type = kind })
                        fields

                let rec result count kind =
                    match kind with
                    | Type.Function(_, rest) when count > 0 -> result (count - 1) rest
                    | _ -> kind

                let use' (parameter: Parameter) =
                    parameter.Name,
                    { Type = parameter.Type
                      Site = sites.Count
                      Form = Form.Local(parameter.Local, []) }

                let record =
                    { Type = result fields.Length kind
                      Site = sites.Count
                      Form = Form.Record(List.map use' parameters) }

                make (
                    if fields.IsEmpty then
                        record.Form
                    else
                        Form.Lambda(parameters, record)
                )
        | Reference.Broken _ -> invalidOp "a checked module has no broken names"

    // ---- Application

    let apply kind range (head: Expr) arguments =
        match head.Form, arguments with
        | _, [] -> head
        | Form.Apply(inner, first), _ -> make kind range (Form.Apply(inner, first @ arguments))
        | Form.Lambda(parameters, { Form = Form.Record fields }), _ when
            fields.Length = List.length arguments
            && List.forall2
                (fun (parameter: Parameter) (_, item) -> item.Form = Form.Local(parameter.Local, []))
                parameters
                fields
            ->
            // A record's constructor with all its arguments.
            make kind range (Form.Record(List.map2 (fun (name, _) argument -> name, argument) fields arguments))
        | _ -> make kind range (Form.Apply(head, arguments))

    // ---- Patterns

    let constant value =
        match value with
        | Literal.Number number -> Constant.Number number
        | Literal.String text -> Constant.String text
        | Literal.Character rune -> Constant.Char rune

    /// Moves everything that needs no test from the pending patterns to the bindings.
    let rec simplify scope (row: Row) : Row =
        let tests = ResizeArray()
        let mutable bound = row.Bound

        let rec look place (pattern: Pattern<Type>) =
            let part step kind =
                Place.Part(place, step, typeIn scope kind)

            match pattern.Form with
            | PatternForm.Bind binder -> bound <- bound.Add(binder.Id, place)
            | PatternForm.Wildcard
            | PatternForm.Unit -> ()
            | PatternForm.Alias(inner, binder) ->
                bound <- bound.Add(binder.Id, place)
                look place inner
            | PatternForm.Tuple items ->
                items
                |> List.iteri (fun index item -> look (part (Step.Item index) item.Type) item)
            | PatternForm.Record fields ->
                let known =
                    match pattern.Type with
                    | Type.Record(known, _) -> known
                    | other -> invalidOp $"a record pattern has the type {other}"

                for name, binder in fields do
                    bound <- bound.Add(binder.Id, part (Step.Label name) known[name])
            | PatternForm.Constructor(info, items) when
                (match info.Kind with
                 | ValueKind.Constructor(owner, _) -> owner <> boolType && (cases owner).Length = 1
                 | _ -> false)
                ->
                let constructor = constructor info

                items
                |> List.iteri (fun index item -> look (part (Step.Argument(constructor, index)) item.Type) item)
            | PatternForm.Constructor _
            | PatternForm.Literal _
            | PatternForm.Nil
            | PatternForm.Cons _ -> tests.Add(place, pattern)
            | PatternForm.Broken _ -> invalidOp "a checked module has no broken patterns"

        for place, pattern in row.Tests do
            look place pattern

        { row with
            Tests = List.ofSeq tests
            Bound = bound }

    let testOf (pattern: Pattern<Type>) =
        match pattern.Form with
        | PatternForm.Constructor({ Kind = ValueKind.Constructor(owner, index) }, _) when owner = boolType ->
            Test.Constant(Constant.Bool((index = 0)))
        | PatternForm.Constructor(info, _) -> Test.Case(constructor info)
        | PatternForm.Nil -> Test.Nil
        | PatternForm.Cons _ -> Test.Cons
        | PatternForm.Literal value -> Test.Constant(constant value)
        | other -> invalidOp $"{other} needs no test"

    let partsOf scope place (pattern: Pattern<Type>) =
        let part step (item: Pattern<Type>) =
            Place.Part(place, step, typeIn scope item.Type), item

        match pattern.Form with
        | PatternForm.Constructor(info, items) when not items.IsEmpty ->
            let constructor = constructor info

            items
            |> List.mapi (fun index item -> part (Step.Argument(constructor, index)) item)
        | PatternForm.Cons(head, tail) ->
            // Every cell of a list written with brackets has the list's own type.
            [ part Step.Head head; part Step.Tail tail ]
        | _ -> []

    let isComplete tests =
        match tests with
        | Test.Case first :: _ -> List.length tests = (cases first.Type).Length
        | Test.Constant(Constant.Bool _) :: _
        | (Test.Nil | Test.Cons) :: _ -> List.length tests = 2
        | _ -> false

    /// Decides by the first test of the first row, which is the order the branches are written in.
    let rec decide scope (binders: BindingId list array) (rows: Row list) : Tree =
        match rows with
        | [] -> invalidOp "the checker has shown that some branch applies"
        | { Tests = [] } as row :: _ -> Tree.Leaf(row.Branch, binders[row.Branch] |> List.map (fun id -> row.Bound[id]))
        | { Tests = (place, _) :: _ } :: _ ->
            let here (row: Row) =
                row.Tests |> List.tryFind (fst >> (=) place) |> Option.map snd

            let without (row: Row) =
                row.Tests |> List.filter (fst >> (<>) place)

            let tests = rows |> List.choose (here >> Option.map testOf) |> List.distinct

            let branches =
                tests
                |> List.map (fun test ->
                    test,
                    rows
                    |> List.choose (fun row ->
                        match here row with
                        | None -> Some row
                        | Some pattern when testOf pattern = test ->
                            Some(
                                simplify
                                    scope
                                    { row with
                                        Tests = partsOf scope place pattern @ without row }
                            )
                        | Some _ -> None)
                    |> decide scope binders)

            let otherwise =
                if isComplete tests then
                    None
                else
                    rows |> List.filter (here >> Option.isNone) |> decide scope binders |> Some

            Tree.Switch(place, branches, otherwise)

    let rec binders (pattern: Pattern<Type>) : (Binder * Type) list =
        match pattern.Form with
        | PatternForm.Bind binder -> [ binder, pattern.Type ]
        | PatternForm.Alias(inner, binder) -> (binder, pattern.Type) :: binders inner
        | PatternForm.Tuple items
        | PatternForm.Constructor(_, items) -> List.collect binders items
        | PatternForm.Cons(head, tail) -> binders head @ binders tail
        | PatternForm.Record fields ->
            let known =
                match pattern.Type with
                | Type.Record(known, _) -> known
                | _ -> Map.empty

            fields |> List.map (fun (name, binder) -> binder, known[name])
        | PatternForm.Wildcard
        | PatternForm.Literal _
        | PatternForm.Unit
        | PatternForm.Nil
        | PatternForm.Broken _ -> []

    /// Where each name of a pattern that always fits is found in its subject.
    let places scope (pattern: Pattern<Type>) =
        let row =
            simplify
                scope
                { Tests = [ Place.Subject, pattern ]
                  Bound = Map.empty
                  Branch = 0 }

        if not row.Tests.IsEmpty then
            invalidOp "the checker has shown that this pattern always fits"

        row.Bound

    /// A place read as an expression. It costs a few reads, so nothing is kept for names that are never used.
    let rec read (subject: Expr) place =
        match place with
        | Place.Subject -> subject
        | Place.Part(inner, step, kind) -> like subject kind (Form.Part(read subject inner, step))

    let plain local name body rest : Expr =
        like
            rest
            rest.Type
            (Form.Let(
                { Recursive = false
                  Bindings =
                    [ { Local = local
                        Name = name
                        Quantified = []
                        Body = body } ] },
                rest
            ))

    /// Binds one value. With type variables, it is bound once for each set of types that `rest` uses it at.
    let bindValue scope name quantified (build: Scope -> Expr) (rest: Entry -> Expr) : Expr =
        if List.isEmpty quantified then
            let body = build scope
            let target = local ()
            let rest = rest (Entry.Local target)
            plain target name body rest
        else
            let wanted =
                { Visible = scope.Visible
                  Quantified = quantified
                  Copies = Dictionary()
                  Shared = None }

            let mutable result = rest (Entry.Value wanted)
            // Unused, it is still evaluated, because that can fail.
            if wanted.Copies.Count = 0 && wanted.Shared.IsNone then
                wanted.Copies[List.map settled quantified] <- local ()

            match wanted.Shared with
            | Some target ->
                let variables, inner = quantify scope quantified

                result <-
                    like
                        result
                        result.Type
                        (Form.Let(
                            { Recursive = false
                              Bindings =
                                [ { Local = target
                                    Name = name
                                    Quantified = variables
                                    Body = build inner } ] },
                            result
                        ))
            | None -> ()

            for copy in Seq.rev (Array.ofSeq wanted.Copies) do
                let inner =
                    { scope with
                        Types = List.fold2 (fun types id kind -> Map.add id kind types) scope.Types quantified copy.Key }

                result <- plain copy.Value name (build inner) result

            result

    let enter id entry scope =
        { scope with
            Entries = scope.Entries.Add(id, entry) }

    // ---- Expressions

    let rec expression scope (expr: Expr<Type>) : Expr =
        let kind = typeIn scope expr.Type
        let make = make kind expr.Range
        let all = List.map (expression scope)

        let fields items =
            items
            |> List.map (fun (name: Identifier, item) -> name.Value, expression scope item)

        match expr.Form with
        | ExprForm.Value target -> reference scope expr.Id kind expr.Range target
        | ExprForm.Literal value -> make (Form.Constant(constant value))
        | ExprForm.Unit -> make (Form.Constant Constant.Unit)
        | ExprForm.Tuple items -> make (Form.Tuple(all items))
        | ExprForm.List items -> make (Form.List(all items))
        | ExprForm.Record items -> make (Form.Record(fields items))
        | ExprForm.Update(target, items) ->
            let target = reference scope expr.Id kind expr.Range target
            make (Form.Update(target, fields items))
        | ExprForm.Access(target, name) -> make (Form.Part(expression scope target, Step.Label name.Value))
        | ExprForm.Accessor name ->
            match kind with
            | Type.Function(argument, result) ->
                let parameter =
                    { Local = local ()
                      Name = "record"
                      Type = argument }

                let body = make (Form.Local(parameter.Local, []))
                let body = { body with Type = argument }
                make (Form.Lambda([ parameter ], like body result (Form.Part(body, Step.Label name.Value))))
            | other -> invalidOp $"an accessor has the type {other}"
        | ExprForm.Negate { Form = ExprForm.Literal(Literal.Number number) } ->
            match number with
            | Integer number -> make (Form.Constant(Constant.Number(Integer -number)))
            // Minus zero is a Float of its own, which a significand cannot say.
            | FloatingPoint(significand, _) when significand.IsZero ->
                make (Form.Negate(make (Form.Constant(Constant.Number number))))
            | FloatingPoint(significand, exponent) ->
                make (Form.Constant(Constant.Number(FloatingPoint(-significand, exponent))))
        | ExprForm.Negate inner -> make (Form.Negate(expression scope inner))
        | ExprForm.Apply(head, arguments) ->
            let head = expression scope head
            apply kind expr.Range head (all arguments)
        | ExprForm.If(condition, yes, no) ->
            make (Form.If(expression scope condition, expression scope yes, expression scope no))
        | ExprForm.Infix(operator, left, right) ->
            let name =
                match operator.Function with
                | Reference.Global info -> Some info.Name
                | Reference.Local binding ->
                    (match scope.Entries[binding] with
                     | Entry.Top(name, _) -> Some name
                     | _ -> None)
                | Reference.Broken _ -> None

            match name |> Option.bind (fun name -> Map.tryFind name operators) with
            | Some(OperatorMeaning.StopsAt answer) ->
                let left, right = expression scope left, expression scope right
                let settled = make (Form.Constant(Constant.Bool answer))

                make (
                    if answer then
                        Form.If(left, settled, right)
                    else
                        Form.If(left, right, settled)
                )
            | Some OperatorMeaning.AppliesLeft ->
                let head = expression scope left
                apply kind expr.Range head [ expression scope right ]
            | Some OperatorMeaning.AppliesRight ->
                let argument = expression scope left
                apply kind expr.Range (expression scope right) [ argument ]
            | None ->
                let left, right = expression scope left, expression scope right
                // The checker keeps the operator's types with the whole expression.
                let functionType = Type.Function(left.Type, Type.Function(right.Type, kind))

                apply
                    kind
                    expr.Range
                    (reference scope expr.Id functionType expr.Range operator.Function)
                    [ left; right ]
        | ExprForm.Lambda(parameters, body) -> lambda scope expr.Range kind parameters body
        | ExprForm.Let(groups, body) -> definitions scope groups body
        | ExprForm.Case(subject, items) ->
            let subject = expression scope subject
            let bound = items |> List.map (fst >> binders) |> Array.ofList

            let rows =
                items
                |> List.mapi (fun index (pattern, _) ->
                    simplify
                        scope
                        { Tests = [ Place.Subject, pattern ]
                          Bound = Map.empty
                          Branch = index })

            let tree = decide scope (bound |> Array.map (List.map (fst >> _.Id))) rows

            let branches =
                items
                |> List.mapi (fun index (_, body) ->
                    let parameters =
                        bound[index]
                        |> List.map (fun (binder, kind) ->
                            binder.Id,
                            { Local = local ()
                              Name = binder.Name
                              Type = typeIn scope kind })

                    let inner =
                        (scope, parameters)
                        ||> List.fold (fun scope (id, parameter) -> enter id (Entry.Local parameter.Local) scope)

                    { Parameters = List.map snd parameters
                      Body = expression inner body })

            make (Form.Match(subject, tree, branches))

    /// A function of these patterns. What they take apart is read at the start of the body.
    and lambda scope range kind (patterns: Pattern<Type> list) body : Expr =
        let inner = ref scope
        let taken = ResizeArray()

        let parameters =
            patterns
            |> List.map (fun pattern ->
                let target, kind = local (), typeIn scope pattern.Type

                let name =
                    match pattern.Form with
                    | PatternForm.Bind binder
                    | PatternForm.Alias(_, binder) -> binder.Name
                    | _ -> "_"

                let places = places scope pattern

                for binder, kind in binders pattern do
                    match places[binder.Id] with
                    | Place.Subject -> inner.Value <- enter binder.Id (Entry.Local target) inner.Value
                    | place ->
                        let part = local ()
                        inner.Value <- enter binder.Id (Entry.Local part) inner.Value
                        taken.Add(struct (part, binder.Name, target, place, pattern))

                { Local = target
                  Name = name
                  Type = kind })

        let mutable body = expression inner.Value body

        for struct (part, name, target, place, pattern) in Seq.rev (taken.ToArray()) do
            let subject =
                make (typeIn scope pattern.Type) pattern.Range (Form.Local(target, []))

            body <- plain part name (read subject place) body

        make kind range (Form.Lambda(parameters, body))

    and functionBody scope (binding: Binding<Type>) parameters : Expr =
        if List.isEmpty parameters then
            expression scope binding.Body
        else
            let kind =
                List.foldBack
                    (fun (pattern: Pattern<Type>) result -> Type.Function(pattern.Type, result))
                    parameters
                    binding.Body.Type

            lambda scope binding.Range (typeIn scope kind) parameters binding.Body

    and definitions scope (groups: BindingGroup<Type> list) body : Expr =
        match groups with
        | [] -> expression scope body
        | { Recursive = false
            Bindings = [ { Head = BindingHead.Function(binder, []) } as binding ] } :: rest when
            (match binding.Body.Form with
             | ExprForm.Lambda _ -> false
             | _ -> true)
            ->
            bindValue
                scope
                binder.Name
                (quantifiers binder.Id)
                (fun scope -> expression scope binding.Body)
                (fun entry -> definitions (enter binder.Id entry scope) rest body)
        | { Recursive = false
            Bindings = [ { Head = BindingHead.Destructure pattern } as binding ] } :: rest ->
            let bound = binders pattern

            let quantified =
                bound
                |> List.collect (fun (binder, _) -> quantifiers binder.Id)
                |> List.distinct

            let whole =
                match pattern.Form with
                | PatternForm.Bind binder
                | PatternForm.Alias(_, binder) -> binder.Name
                | _ -> "_"

            bindValue scope whole quantified (fun scope -> expression scope binding.Body) (fun subject ->
                let rec each scope (remaining: (Binder * Type) list) =
                    match remaining with
                    | [] -> definitions scope rest body
                    | (binder, _) :: others ->
                        let build (inner: Scope) =
                            // The whole value, at this name's types. The other names' variables do not matter here.
                            let target =
                                match subject with
                                | Entry.Local target -> Form.Local(target, [])
                                | _ ->
                                    (reference
                                        (enter binder.Id subject inner)
                                        -1
                                        Type.Unit
                                        pattern.Range
                                        (Reference.Local binder.Id))
                                        .Form

                            let subject = make (typeIn inner pattern.Type) pattern.Range target
                            read subject (Map.find binder.Id (places inner pattern))

                        bindValue scope binder.Name (quantifiers binder.Id) build (fun entry ->
                            each (enter binder.Id entry scope) others)

                each scope bound)
        | group :: rest ->
            let targets =
                group.Bindings
                |> List.map (fun binding ->
                    match binding.Head with
                    | BindingHead.Function(binder, parameters) -> binder, parameters, local (), binding
                    | BindingHead.Destructure _ -> invalidOp "only functions can refer to one another")

            let inner =
                (scope, targets)
                ||> List.fold (fun scope (binder, _, target, _) ->
                    enter binder.Id (Entry.General(target, quantifiers binder.Id)) scope)

            let bindings =
                targets
                |> List.map (fun (binder, parameters, target, binding) ->
                    let quantified, own = quantify inner (quantifiers binder.Id)

                    { Local = target
                      Name = binder.Name
                      Quantified = quantified
                      Body = functionBody own binding parameters })

            let rest = definitions inner rest body

            like
                rest
                rest.Type
                (Form.Let(
                    { Recursive = group.Recursive
                      Bindings = bindings },
                    rest
                ))

    // ---- The module

    member _.Run() : Module =
        let heads =
            source.Groups
            |> List.map (fun group ->
                group.Recursive,
                group.Bindings
                |> List.map (fun binding ->
                    match binding.Head with
                    | BindingHead.Function(binder, parameters) -> binder, parameters, binding
                    | BindingHead.Destructure _ -> invalidOp "a pattern cannot be defined at the top of a module"))

        let scope =
            { Types = Map.empty
              Visible = Set.empty
              Entries =
                Map.ofList
                    [ for _, members in heads do
                          for binder, _, _ in members do
                              binder.Id, Entry.Top(binder.Global.Value, quantifiers binder.Id) ] }

        let invariantHeads =
            heads
            |> List.collect snd
            |> List.filter (fun (binder, _, _) ->
                binder.Name.StartsWith("$invariant/", System.StringComparison.Ordinal))

        let heads =
            heads
            |> List.map (fun (recursive, members) ->
                recursive,
                members
                |> List.filter (fun (binder, _, _) ->
                    not (binder.Name.StartsWith("$invariant/", System.StringComparison.Ordinal))))
            |> List.filter (snd >> List.isEmpty >> not)

        let conditionScopes = Dictionary<BindingId, Scope>()

        let definitions =
            heads
            |> List.map (fun (recursive, members) ->
                recursive,
                members
                |> List.map (fun (binder, parameters, binding) ->
                    let quantified, inner = quantify scope (quantifiers binder.Id)

                    if not binding.Conditions.IsEmpty then
                        conditionScopes[binder.Id] <- inner

                    ({ Name = binder.Global.Value
                       Quantified = quantified
                       Body = functionBody inner binding parameters }
                    : Definition)))

        let conditions =
            [ for _, members in heads do
                  for binder, parameters, binding in
                      members |> List.filter (fun (_, _, binding) -> not binding.Conditions.IsEmpty) do
                      let inner = conditionScopes[binder.Id]

                      for kind in [ Requires; Ensures ] do
                          for number, condition in
                              binding.Conditions
                              |> List.filter (fun condition -> condition.Kind = kind)
                              |> List.indexed do
                              let parameters =
                                  parameters
                                  @ (condition.Result
                                     |> Option.toList
                                     |> List.map (fun result ->
                                         ({ Id = -1
                                            Range = condition.Range
                                            Type = binding.Body.Type
                                            Form = PatternForm.Bind result }
                                         : Pattern<Type>)))

                              let predicate = functionBody inner { binding with Body = condition.Body } parameters

                              let text =
                                  source.Source.Text.Substring(
                                      condition.Body.Range.Start.Offset,
                                      condition.Body.Range.End.Offset - condition.Body.Range.Start.Offset
                                  )

                              yield
                                  { Function = binder.Global.Value
                                    Kind = kind
                                    Number = number + 1
                                    Predicate =
                                      { predicate with
                                          Site = site condition.Range }
                                    Text = text
                                    Range = condition.Range } ]

        let invariants =
            invariantHeads
            |> List.map (fun (binder, parameters, binding) ->
                let quantified, inner = quantify scope (quantifiers binder.Id)
                let body = functionBody inner binding parameters

                let name =
                    { binder.Global.Value with
                        Name = binder.Name.Substring("$invariant/".Length) }

                { Definition =
                    { Name = name
                      Quantified = quantified
                      Body = body }
                  Target = fst (Arrows.split body.Type) |> List.head
                  Text =
                    source.Source.Text.Substring(
                        binding.Range.Start.Offset,
                        binding.Range.End.Offset - binding.Range.Start.Offset
                    ) })

        { Id = home
          Path = source.Source.Path
          Document = source.Source.Path
          Definitions = definitions
          Sites = sites.ToArray()
          Conditions = conditions
          Invariants = invariants
          SourceText = source.Source.Text
          SourceHash =
            System.Security.Cryptography.SHA256.HashData(System.Text.Encoding.UTF8.GetBytes source.Source.Text)
          Annotations =
            [ for _, members in heads do
                  for binder, _, binding in members do
                      match binding.SourceAnnotation with
                      | Some annotation -> yield binder.Global.Value, annotation
                      | None -> () ]
            |> Map.ofList
          Exports = source.Interface.Values.Keys |> Set.ofSeq
          Externals = externals |> Seq.map (fun entry -> entry.Key, entry.Value) |> Map.ofSeq
          Types =
            [ for KeyValue(name, info) in source.Types do
                  match info.Shape with
                  | TypeShape.Alias _ -> ()
                  | TypeShape.Union cases when name <> boolType ->
                      { Name = name
                        Parameters = info.Parameters
                        Cases =
                          cases
                          |> List.map (fun case ->
                              { Type = name
                                Index = case.Index
                                Name = case.Name.Name
                                Arity = case.Arguments.Length },
                              case.Arguments) }
                  | TypeShape.Union _
                  | TypeShape.Opaque
                  | TypeShape.Intrinsic ->
                      { Name = name
                        Parameters = info.Parameters
                        Cases = [] } ] }

/// `interfaces` is what the module's imports offer, and `meanings` what the library catalog says.
let run meanings interfaces (source: CheckedModule) : Module =
    Deep.run (fun () -> Lowering(meanings, interfaces, source).Run())
