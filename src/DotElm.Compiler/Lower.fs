/// Turns a checked module into core. It trusts the checker and never infers anything again.
module DotElm.Compiler.Core.Lower

open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

/// What a name in the checked tree has become.
[<RequireQualifiedAccess>]
type private Entry =
    | Local of Core.Local
    /// A function, compiled once for every type it is used at. Uses without types are its own, inside its group.
    | General of Core.Local * quantified: int list
    /// A value with type variables. Its uses ask for the types they need, and each gets a binding of its own, evaluated once.
    | Value of Wanted
    | Top of GlobalName * quantified: int list
and private Wanted = {
    /// The variables that mean something where the value is bound.
    Visible: Set<int>
    Quantified: int list
    Copies: Dictionary<Type list, Core.Local>
    /// For uses at types that only exist further in. It is evaluated again for each of them.
    mutable Shared: Core.Local option
}

type private Scope = { Entries: Map<BindingId, Entry>; Types: Map<int, Type>; Visible: Set<int> }
type private DefinitionHead = { Binder: Binder; Parameters: Pattern<Type> list; Binding: Binding<Type> }
type private DefinitionGroup = { Recursive: bool; Heads: DefinitionHead list }

/// One line of a match that has not been decided yet: the tests still to pass, and what is bound so far.
type private Row = { Tests: (Place * Pattern<Type>) list; Bound: Map<BindingId, Place>; Branch: int }

// Temporary gift variables descend from the top of the id range, apart from checked source variables.
let private highestCheckedVariable = System.Int32.MaxValue / 2

let private instantiate variables body =
    let variables = Map.ofList variables
    Types.substitute (fun id -> variables[id]) body

type private GiftInference() =
    let substitutions = Dictionary<int, Type>()
    let mutable nextVariable = System.Int32.MaxValue

    member _.Fresh(variables: TypeVariable list) =
        variables
        |> List.map (fun variable ->
            nextVariable <- nextVariable - 1
            variable.Id, Type.Variable nextVariable)

    member this.Settle(kind) =
        kind
        |> Types.substitute (fun id ->
            match substitutions.TryGetValue id with
            | true, kind -> this.Settle kind
            | false, _ -> Type.Variable id)

    member this.Equal(left, right) =
        match this.Settle left, this.Settle right with
        | Type.Variable id, other
        | other, Type.Variable id when id > highestCheckedVariable ->
            if other <> Type.Variable id then substitutions[id] <- other
        | Type.Named(_, left), Type.Named(_, right)
        | Type.Tuple left, Type.Tuple right -> List.iter2 (fun left right -> this.Equal(left, right)) left right
        | Type.Function(leftArgument, leftResult), Type.Function(rightArgument, rightResult) ->
            this.Equal(leftArgument, rightArgument)
            this.Equal(leftResult, rightResult)
        | Type.Record(left, None), Type.Record(right, None) ->
            for KeyValue(name, kind) in left do
                this.Equal(kind, right[name])
        // every other form: the checker has already established agreement; only temporary variables need solving.
        | _ -> ()

    member this.Decide(kind) =
        this.Settle kind
        |> Types.substitute (fun id ->
            // Nothing depends on a temporary variable that is still open here.
            if id <= highestCheckedVariable then Type.Variable id else Type.Unit)

[<RequireQualifiedAccess>]
type private Given =
    | Definition of (Type list -> Form)
    | Constructor of (Type list -> Form)
    /// Its type is a function from the record to itself.
    | Record

type private GivenFunction = { Given: Given; Variables: (int * Type) list; Type: Type }

let rec private flattenRecordArguments kind =
    match kind with
    | Type.Function(Type.Record(fields, None), result) ->
        Map.foldBack (fun _ field result -> Type.Function(field, result)) fields (flattenRecordArguments result)
    | Type.Function(argument, result) -> Type.Function(argument, flattenRecordArguments result)
    // every other form: only function arguments can be flattened.
    | _ -> kind

let private givenFunctionType (supplied: GivenFunction) =
    match supplied.Given with
    | Given.Constructor _
    | Given.Record -> flattenRecordArguments supplied.Type
    | Given.Definition _ -> supplied.Type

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
                { source.Variables[id] with Id = variables - 1 })
        quantified,
        {
            scope with
                Types =
                    List.fold2
                        (fun types id (variable: TypeVariable) -> Map.add id (Type.Variable variable.Id) types)
                        scope.Types
                        ids
                        quantified
                Visible = (scope.Visible, quantified) ||> List.fold (fun visible variable -> visible.Add variable.Id)
        }

    let quantifiers binding =
        match source.Quantifiers.TryGetValue binding with
        | true, ids -> ids
        | _ -> []

    let make kind range form : Expr = { Type = kind; Site = site range; Form = form }
    let like (original: Expr) kind form : Expr = { Type = kind; Site = original.Site; Form = form }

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
        | ValueKind.Constructor(owner, index) -> {
            Type = owner
            Index = index
            Name = info.Name.Name
            Arity = Arrows.split info.Scheme.Body |> fst |> List.length
          }
        | _ -> invalidOp $"{info.Name.Name} is not a constructor"

    let localGiven name =
        let case =
            source.Types
            |> Seq.tryPick (fun entry ->
                match entry.Value.Shape with
                | TypeShape.Union cases ->
                    cases
                    |> List.tryFind (fun case -> case.Name.Name = name)
                    |> Option.map (fun case -> entry.Key, case)
                | TypeShape.Alias _
                | TypeShape.Opaque
                | TypeShape.Intrinsic -> None)
        match case with
        | Some(owner, case) ->
            let form types =
                Form.Constructor(
                    { Type = owner; Index = case.Index; Name = name; Arity = case.Arguments.Length },
                    types
                )
            Given.Constructor form, case.Scheme
        | None ->
            match Map.tryFind { Module = home; Name = name } source.Types with
            | Some { Shape = TypeShape.Alias(Type.Record _ as record); Parameters = parameters } ->
                Given.Record, { Variables = parameters; Body = Type.Function(record, record) }
            | _ ->
                let binder =
                    source.Groups
                    |> List.pick (fun group ->
                        group.Bindings
                        |> List.tryPick (fun binding ->
                            match binding.Head with
                            | BindingHead.Function(binder, _) when binder.Name = name -> Some binder
                            | _ -> None))
                Given.Definition(fun types -> Form.Global(binder.Global.Value, types)), source.Schemes[binder.Id]

    let givenFunction (inference: GiftInference) (other, name) =
        let given, scheme =
            match other with
            | Some id when id <> home ->
                let info = interfaces[id].Values[name]
                let form types =
                    match info.Kind with
                    | ValueKind.Definition -> Form.Global(info.Name, types)
                    | _ -> invalidOp $"{info.Name.Name} is no definition, so it cannot be given"
                Given.Definition form, info.Scheme
            | Some _
            | None -> localGiven name
        let variables = inference.Fresh scheme.Variables
        { Given = given; Variables = variables; Type = instantiate variables scheme.Body }

    let givenArgument (inference: GiftInference) range (supplied: GivenFunction) =
        let kind = inference.Decide supplied.Type
        let plain =
            match supplied.Given with
            | Given.Definition form
            | Given.Constructor form ->
                Some(make kind range (form (supplied.Variables |> List.map (snd >> inference.Decide))))
            | Given.Record -> None
        match plain with
        | Some plain when givenFunctionType supplied = supplied.Type -> plain
        | _ ->
            let parts =
                (Arrows.split kind |> fst)
                |> List.mapi (fun index argument ->
                    let parameter name kind = { Local = local (); Name = name; Type = kind }
                    let useParameter (parameter: Parameter) =
                        make parameter.Type range (Form.Local(parameter.Local, []))
                    match argument with
                    | Type.Record(fields, None) ->
                        let parameters = fields |> Map.toList |> List.map (fun (name, kind) -> parameter name kind)
                        parameters,
                        make
                            argument
                            range
                            (Form.Record(parameters |> List.map (fun item -> item.Name, useParameter item)))
                    | _ ->
                        let parameter = parameter $"given{index}" argument
                        [ parameter ], useParameter parameter)
            let arguments = List.map snd parts
            let body =
                match plain with
                | Some plain -> make (Arrows.split kind |> snd) range (Form.Apply(plain, arguments))
                | None -> List.head arguments
            make (flattenRecordArguments kind) range (Form.Lambda(List.collect fst parts, body))

    let givenExternal (gift: Gift) view kind range : Expr =
        let inference = GiftInference()
        let own = inference.Fresh gift.Scheme.Variables
        let functions = gift.Functions |> List.map (givenFunction inference)
        let text = Type.Named(source.Primitives[Primitive.String], [])
        let whole =
            List.foldBack (fun supplied result -> Type.Function(givenFunctionType supplied, result)) functions kind
        let whole = if gift.Named then Type.Function(text, whole) else whole
        inference.Equal(instantiate own gift.Scheme.Body, whole)
        let arguments = functions |> List.map (givenArgument inference range)
        let name = make text range (Form.Constant(Constant.String(System.String.Join(".", home.Name))))
        let head = make (inference.Decide whole) range (Form.External(view, own |> List.map (snd >> inference.Decide)))
        make kind range (Form.Apply(head, (if gift.Named then name :: arguments else arguments)))

    let recordConstructor kind (fields: string list) =
        let parameters =
            (Arrows.split kind |> fst)
            |> List.truncate fields.Length
            |> List.map2 (fun name kind -> { Local = local (); Name = name; Type = kind }) fields
        let rec result count kind =
            match kind with
            | Type.Function(_, rest) when count > 0 -> result (count - 1) rest
            | _ -> kind
        let field (parameter: Parameter) =
            parameter.Name, { Type = parameter.Type; Site = sites.Count; Form = Form.Local(parameter.Local, []) }
        let record = {
            Type = result fields.Length kind
            Site = sites.Count
            Form = Form.Record(List.map field parameters)
        }
        if fields.IsEmpty then record.Form else Form.Lambda(parameters, record)

    let reference scope id kind range target : Expr =
        let given =
            match source.Instantiations.TryGetValue id with
            | true, types -> List.map (typeIn scope) types
            | _ -> []
        /// Inside its own group a definition is used at its own types.
        let types quantified =
            if given.IsEmpty then quantified |> List.map (fun id -> typeIn scope (Type.Variable id)) else given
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
                    if wanted.Shared.IsNone then wanted.Shared <- Some(local ())
                    make (Form.Local(wanted.Shared.Value, types))
        | Reference.Global info ->
            match info.Kind with
            | ValueKind.Definition -> make (Form.Global(info.Name, given))
            | ValueKind.External view ->
                match Map.tryFind view meanings.Gifts with
                | Some gift ->
                    externals[view] <- gift.Scheme
                    givenExternal gift view kind range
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
                    | other -> invalidOp $"a constructor makes {CoreText.typeText other}"
                make (Form.Constructor(constructor info, result kind))
            | ValueKind.RecordConstructor fields -> make (recordConstructor kind fields)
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
            let part step kind = Place.Part(place, step, typeIn scope kind)
            match pattern.Form with
            | PatternForm.Bind binder -> bound <- bound.Add(binder.Id, place)
            | PatternForm.Wildcard
            | PatternForm.Unit -> ()
            | PatternForm.Alias(inner, binder) ->
                bound <- bound.Add(binder.Id, place)
                look place inner
            | PatternForm.Tuple items ->
                items |> List.iteri (fun index item -> look (part (Step.Item index) item.Type) item)
            | PatternForm.Record fields ->
                let known =
                    match pattern.Type with
                    | Type.Record(known, _) -> known
                    | other -> invalidOp $"a record pattern has the type {CoreText.typeText other}"
                for name, binder in fields do
                    bound <- bound.Add(binder.Id, part (Step.Label name) known[name])
            | PatternForm.Constructor(info, items) when
                (match info.Kind with
                 | ValueKind.Constructor(owner, _) -> owner <> boolType && (cases owner).Length = 1
                 | _ -> false)
                ->
                let constructor = constructor info
                items |> List.iteri (fun index item -> look (part (Step.Argument(constructor, index)) item.Type) item)
            | PatternForm.Constructor _
            | PatternForm.Literal _
            | PatternForm.Nil
            | PatternForm.Cons _ -> tests.Add(place, pattern)
            | PatternForm.Broken _ -> invalidOp "a checked module has no broken patterns"
        for place, pattern in row.Tests do
            look place pattern
        { row with Tests = List.ofSeq tests; Bound = bound }

    let testOf (pattern: Pattern<Type>) =
        match pattern.Form with
        | PatternForm.Constructor({ Kind = ValueKind.Constructor(owner, index) }, _) when owner = boolType ->
            Test.Constant(Constant.Bool((index = 0)))
        | PatternForm.Constructor(info, _) -> Test.Case(constructor info)
        | PatternForm.Nil -> Test.Nil
        | PatternForm.Cons _ -> Test.Cons
        | PatternForm.Literal value -> Test.Constant(constant value)
        | _ -> invalidOp "a pattern that always fits needs no test"

    let partsOf scope place (pattern: Pattern<Type>) =
        let part step (item: Pattern<Type>) = Place.Part(place, step, typeIn scope item.Type), item
        match pattern.Form with
        | PatternForm.Constructor(info, items) when not items.IsEmpty ->
            let constructor = constructor info
            items |> List.mapi (fun index item -> part (Step.Argument(constructor, index)) item)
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
            let here (row: Row) = row.Tests |> List.tryFind (fst >> (=) place) |> Option.map snd
            let without (row: Row) = row.Tests |> List.filter (fst >> (<>) place)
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
                            Some(simplify scope { row with Tests = partsOf scope place pattern @ without row })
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
        let row = simplify scope { Tests = [ Place.Subject, pattern ]; Bound = Map.empty; Branch = 0 }
        if not row.Tests.IsEmpty then invalidOp "the checker has shown that this pattern always fits"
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
                { Recursive = false; Bindings = [ { Local = local; Name = name; Quantified = []; Body = body } ] },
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
            let wanted = { Visible = scope.Visible; Quantified = quantified; Copies = Dictionary(); Shared = None }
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
                            {
                                Recursive = false
                                Bindings = [
                                    { Local = target; Name = name; Quantified = variables; Body = build inner }
                                ]
                            },
                            result
                        ))
            | None -> ()
            for copy in Seq.rev (Array.ofSeq wanted.Copies) do
                let inner = {
                    scope with
                        Types = List.fold2 (fun types id kind -> Map.add id kind types) scope.Types quantified copy.Key
                }
                result <- plain copy.Value name (build inner) result
            result

    let enter id entry scope = { scope with Entries = scope.Entries.Add(id, entry) }

    // ---- Expressions

    let rec expression scope (syntax: Expr<Type>) : Expr =
        let kind = typeIn scope syntax.Type
        let make = make kind syntax.Range
        let all = List.map (expression scope)
        let fields items = items |> List.map (fun (name: Identifier, item) -> name.Value, expression scope item)
        match syntax.Form with
        | ExprForm.Value target -> reference scope syntax.Id kind syntax.Range target
        | ExprForm.Literal value -> make (Form.Constant(constant value))
        | ExprForm.Unit -> make (Form.Constant Constant.Unit)
        | ExprForm.Tuple items -> make (Form.Tuple(all items))
        | ExprForm.List items -> make (Form.List(all items))
        | ExprForm.Record items -> make (Form.Record(fields items))
        | ExprForm.Update(target, items) ->
            let target = reference scope syntax.Id kind syntax.Range target
            make (Form.Update(target, fields items))
        | ExprForm.Access(target, name) -> make (Form.Part(expression scope target, Step.Label name.Value))
        | ExprForm.Accessor name ->
            match kind with
            | Type.Function(argument, result) ->
                let parameter = { Local = local (); Name = "record"; Type = argument }
                let body = make (Form.Local(parameter.Local, []))
                let body = { body with Type = argument }
                make (Form.Lambda([ parameter ], like body result (Form.Part(body, Step.Label name.Value))))
            | other -> invalidOp $"an accessor has the type {CoreText.typeText other}"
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
            apply kind syntax.Range head (all arguments)
        | ExprForm.If(condition, whenTrue, whenFalse) ->
            make (Form.If(expression scope condition, expression scope whenTrue, expression scope whenFalse))
        | ExprForm.Infix(operator, left, right) -> infix scope kind syntax (operator, left, right)
        | ExprForm.Lambda(parameters, body) -> lambda scope syntax.Range kind parameters body
        | ExprForm.Let(groups, body) -> definitions scope groups body
        | ExprForm.Case(subject, items) -> caseExpression scope kind syntax.Range subject items

    and caseExpression scope kind range subject items =
        let subject = expression scope subject
        let bound = items |> List.map (fst >> binders) |> Array.ofList
        let rows =
            items
            |> List.mapi (fun index (pattern, _) ->
                simplify scope { Tests = [ Place.Subject, pattern ]; Bound = Map.empty; Branch = index })
        let tree = decide scope (bound |> Array.map (List.map (fst >> _.Id))) rows
        let branches =
            items
            |> List.mapi (fun index (_, body) ->
                let parameters =
                    bound[index]
                    |> List.map (fun (binder, kind) ->
                        binder.Id, { Local = local (); Name = binder.Name; Type = typeIn scope kind })
                let inner =
                    (scope, parameters)
                    ||> List.fold (fun scope (id, parameter) -> enter id (Entry.Local parameter.Local) scope)
                { Parameters = List.map snd parameters; Body = expression inner body })
        make kind range (Form.Match(subject, tree, branches))

    and infix scope kind (syntax: Expr<Type>) (operator: ResolvedOperator, left, right) =
        let make = make kind syntax.Range
        let name =
            match operator.Function with
            | Reference.Global info -> Some info.Name
            | Reference.Local binding ->
                match scope.Entries[binding] with
                | Entry.Top(name, _) -> Some name
                | Entry.Local _
                | Entry.General _
                | Entry.Value _ -> None
            | Reference.Broken _ -> None
        match name |> Option.bind (fun name -> Map.tryFind name operators) with
        | Some(OperatorMeaning.StopsAt answer) ->
            let left, right = expression scope left, expression scope right
            let settled = make (Form.Constant(Constant.Bool answer))
            make (if answer then Form.If(left, settled, right) else Form.If(left, right, settled))
        | Some OperatorMeaning.AppliesLeft ->
            let head = expression scope left
            apply kind syntax.Range head [ expression scope right ]
        | Some OperatorMeaning.AppliesRight ->
            let argument = expression scope left
            apply kind syntax.Range (expression scope right) [ argument ]
        | None ->
            let left, right = expression scope left, expression scope right
            // The checker keeps the operator's types with the whole expression.
            let functionType = Type.Function(left.Type, Type.Function(right.Type, kind))
            apply kind syntax.Range (reference scope syntax.Id functionType syntax.Range operator.Function) [
                left
                right
            ]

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
                { Local = target; Name = name; Type = kind })
        let mutable body = expression inner.Value body
        for struct (part, name, target, place, pattern) in Seq.rev (taken.ToArray()) do
            let subject = make (typeIn scope pattern.Type) pattern.Range (Form.Local(target, []))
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
        | { Recursive = false; Bindings = [ { Head = BindingHead.Function(binder, []) } as binding ] } :: rest when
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
        | { Recursive = false; Bindings = [ { Head = BindingHead.Destructure pattern } as binding ] } :: rest ->
            destructure scope binding pattern rest body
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
                    {
                        Local = target
                        Name = binder.Name
                        Quantified = quantified
                        Body = functionBody own binding parameters
                    })
            let rest = definitions inner rest body
            like rest rest.Type (Form.Let({ Recursive = group.Recursive; Bindings = bindings }, rest))

    and destructure scope (binding: Binding<Type>) (pattern: Pattern<Type>) rest body =
        let bound = binders pattern
        let quantified = bound |> List.collect (fun (binder, _) -> quantifiers binder.Id) |> List.distinct
        let name =
            match pattern.Form with
            | PatternForm.Bind binder
            | PatternForm.Alias(_, binder) -> binder.Name
            | _ -> "_"
        bindValue scope name quantified (fun scope -> expression scope binding.Body) (fun subject ->
            let rec bindEach scope (remaining: (Binder * Type) list) =
                match remaining with
                | [] -> definitions scope rest body
                | (binder, _) :: others ->
                    let build (inner: Scope) =
                        // Other binders' variables do not matter to this name's view of the whole value.
                        let target =
                            match subject with
                            | Entry.Local target -> Form.Local(target, [])
                            | Entry.General _
                            | Entry.Top _
                            | Entry.Value _ ->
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
                        bindEach (enter binder.Id entry scope) others)
            bindEach scope bound)

    // ---- The module

    let moduleHeads () =
        source.Groups
        |> List.map (fun group -> {
            Recursive = group.Recursive
            Heads =
                group.Bindings
                |> List.map (fun binding ->
                    match binding.Head with
                    | BindingHead.Function(binder, parameters) -> {
                        Binder = binder
                        Parameters = parameters
                        Binding = binding
                      }
                    | BindingHead.Destructure _ -> invalidOp "a pattern cannot be defined at the top of a module")
        })

    let moduleScope heads = {
        Types = Map.empty
        Visible = Set.empty
        Entries =
            Map.ofList [
                for group in heads do
                    for head in group.Heads do
                        head.Binder.Id, Entry.Top(head.Binder.Global.Value, quantifiers head.Binder.Id)
            ]
    }

    let isInvariant head = head.Binder.Name.StartsWith("$invariant/", System.StringComparison.Ordinal)

    let moduleDefinitions scope (conditionScopes: Dictionary<BindingId, Scope>) heads =
        heads
        |> List.map (fun group ->
            group.Recursive,
            group.Heads
            |> List.map (fun head ->
                let quantified, inner = quantify scope (quantifiers head.Binder.Id)
                if not head.Binding.Conditions.IsEmpty then conditionScopes[head.Binder.Id] <- inner
                ({
                    Name = head.Binder.Global.Value
                    Quantified = quantified
                    Body = functionBody inner head.Binding head.Parameters
                }
                : Definition)))

    let moduleCondition scope head number (condition: BindingCondition<Type>) : Condition =
        let parameters =
            head.Parameters
            @ (condition.Result
               |> Option.toList
               |> List.map (fun result ->
                   ({ Id = -1; Range = condition.Range; Type = head.Binding.Body.Type; Form = PatternForm.Bind result }
                   : Pattern<Type>)))
        let predicate = functionBody scope { head.Binding with Body = condition.Body } parameters
        let text =
            source.Source.Text.Substring(
                condition.Body.Range.Start.Offset,
                condition.Body.Range.End.Offset - condition.Body.Range.Start.Offset
            )
        {
            Function = head.Binder.Global.Value
            Kind = condition.Kind
            Number = number + 1
            Predicate = { predicate with Site = site condition.Range }
            Text = text
            Range = condition.Range
        }

    let moduleConditions (scopes: Dictionary<BindingId, Scope>) heads = [
        for group in heads do
            for head in group.Heads |> List.filter (fun head -> not head.Binding.Conditions.IsEmpty) do
                let inner = scopes[head.Binder.Id]
                for kind in [ Requires; Ensures ] do
                    let conditions = head.Binding.Conditions |> List.filter (fun condition -> condition.Kind = kind)
                    for number, condition in List.indexed conditions do
                        moduleCondition inner head number condition
    ]

    let moduleInvariants scope heads =
        heads
        |> List.map (fun head ->
            let quantified, inner = quantify scope (quantifiers head.Binder.Id)
            let body = functionBody inner head.Binding head.Parameters
            let name = { head.Binder.Global.Value with Name = head.Binder.Name.Substring("$invariant/".Length) }
            {
                Definition = { Name = name; Quantified = quantified; Body = body }
                Target = fst (Arrows.split body.Type) |> List.head
                Text =
                    source.Source.Text.Substring(
                        head.Binding.Range.Start.Offset,
                        head.Binding.Range.End.Offset - head.Binding.Range.Start.Offset
                    )
            })

    let moduleAnnotations heads =
        [
            for group in heads do
                for head in group.Heads do
                    match head.Binding.SourceAnnotation with
                    | Some annotation -> yield head.Binder.Global.Value, annotation
                    | None -> ()
        ]
        |> Map.ofList

    let moduleTypes () = [
        for KeyValue(name, info) in source.Types do
            match info.Shape with
            | TypeShape.Alias _ -> ()
            | TypeShape.Union cases when name <> boolType -> {
                Name = name
                Parameters = info.Parameters
                Cases =
                    cases
                    |> List.map (fun case ->
                        { Type = name; Index = case.Index; Name = case.Name.Name; Arity = case.Arguments.Length },
                        case.Arguments)
              }
            | TypeShape.Union _
            | TypeShape.Opaque
            | TypeShape.Intrinsic -> { Name = name; Parameters = info.Parameters; Cases = [] }
    ]

    member _.Run() : Module =
        let allHeads = moduleHeads ()
        let scope = moduleScope allHeads
        let invariantHeads = allHeads |> List.collect _.Heads |> List.filter isInvariant
        let heads =
            allHeads
            |> List.map (fun group -> { group with Heads = group.Heads |> List.filter (isInvariant >> not) })
            |> List.filter (fun group -> not group.Heads.IsEmpty)
        let conditionScopes = Dictionary<BindingId, Scope>()
        let definitions = moduleDefinitions scope conditionScopes heads
        let conditions = moduleConditions conditionScopes heads
        let invariants = moduleInvariants scope invariantHeads
        {
            Id = home
            Path = source.Source.Path
            Document = source.Source.Path
            Definitions = definitions
            Sites = sites.ToArray()
            Conditions = conditions
            Invariants = invariants
            SourceText = source.Source.Text
            SourceHash =
                System.Security.Cryptography.SHA256.HashData(System.Text.Encoding.UTF8.GetBytes source.Source.Text)
            Annotations = moduleAnnotations heads
            Exports = source.Interface.Values.Keys |> Set.ofSeq
            Externals = externals |> Seq.map (fun entry -> entry.Key, entry.Value) |> Map.ofSeq
            Types = moduleTypes ()
        }

/// `interfaces` is what the module's imports offer, and `meanings` what the library catalog says.
let run meanings interfaces (source: CheckedModule) : Module =
    Deep.run (fun () -> Lowering(meanings, interfaces, source).Run())
