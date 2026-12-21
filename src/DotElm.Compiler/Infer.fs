/// Gives every expression, pattern and definition of a resolved module its type.
module internal DotElm.Compiler.Checking.Infer

open System
open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking

[<RequireQualifiedAccess>]
type private Entry =
    /// One type, shared by every use: a parameter, or a definition still being worked out.
    | Single of Type
    | General of Scheme
    /// From a signature. Its variables are numbered on their own, so they must never be looked up in the solver.
    | Declared of Scheme

[<RequireQualifiedAccess>]
type private Work =
    | Check of Expr<unit> * expected: Type
    /// An operator's result, once both of its sides have been checked.
    | Settle of Expr<unit> * expected: Type * actual: Type

type private Scope = { Level: int; Names: Map<string, Type> }

let private deeper scope = { scope with Level = scope.Level + 1 }

let private annotationNames (binding: Binding<unit>) =
    let rec names (written: Located<TypeSyntax>) =
        match written.Value with
        | TypeVariable name -> [ name.Value ]
        | TypeApplication(head, arguments) -> names head @ List.collect names arguments
        | FunctionType(argument, result) -> names argument @ names result
        | TupleType items -> List.collect names items
        | RecordType(tail, fields) ->
            (tail |> Option.map _.Value |> Option.toList)
            @ (fields |> List.collect (fun field -> names field.Value.Type))
        | _ -> []
    binding.SourceAnnotation
    |> Option.map (names >> List.distinct >> List.indexed >> Map.ofList)
    |> Option.defaultValue Map.empty

type private Inference(resolved: ResolvedModule) =
    let context = resolved.Context
    let arena = Solve.create ()
    let diagnostics = Diagnostics.Collector(context.Source.Path, [])
    let entries = Dictionary<BindingId, Entry>()
    let quantifiers = Dictionary<BindingId, int list>()
    let types = Dictionary<NodeId, Type>()
    let instantiations = Dictionary<NodeId, Type list>()
    /// The errors that make the definition being worked out unreliable, whether found in it or inherited.
    let mutable taint = HashSet<DiagnosticId>()

    let primitive kind = Type.Named(context.Primitives[kind], [])
    let int, float, bool = primitive Primitive.Int, primitive Primitive.Float, primitive Primitive.Bool
    let char, string = primitive Primitive.Char, primitive Primitive.String
    let list item = Type.Named(context.Primitives[Primitive.List], [ item ])

    let fresh level = Solve.fresh level.Level Constraint.Any false Solve.Rigidity.Flexible arena
    let number level = Solve.fresh level.Level Constraint.Number false Solve.Rigidity.Flexible arena
    let openRecord level fields =
        match Solve.fresh level.Level Constraint.Any true Solve.Rigidity.Flexible arena with
        | Type.Variable rest -> Type.Record(Map.ofList fields, Some rest)
        | other -> other
    let root kind = Solve.root kind arena

    // ---- Errors

    let report code (range: SourceRange) expected found related =
        let id = diagnostics.Report code range expected found related
        taint.Add id |> ignore
        id

    let text kind =
        let frozen = Solve.freeze kind arena
        TypeText.mono (Solve.variables arena) frozen

    /// Requires two types to be equal, or reports it once and gives up on whatever the failure leaves unknown.
    let require (range: SourceRange) related expected actual =
        match Solve.unify expected actual arena with
        | Ok() -> true
        | Error { Kind = kind; Variables = variables } ->
            let id =
                match kind with
                | Solve.FailureKind.Mismatch(expected, actual) ->
                    match TypeText.monoAll variables [ expected; actual ] with
                    | [ expected; actual ] -> report "T001" range expected actual related
                    | _ -> invalidOp "one text for each type"
                | Solve.FailureKind.Infinite(id, kind) ->
                    let sides = TypeText.monoAll variables [ Type.Variable id; kind ]
                    report "T002" range "finite type" (String.Join(" = ", sides)) related
            Solve.poison [ id ] expected arena
            false

    let unknowns = HashSet<DiagnosticId>()
    let inherit' ids =
        for id in ids do
            taint.Add id |> ignore
            unknowns.Add id |> ignore
    let broken ids =
        inherit' ids
        Type.Poison ids

    let describeFields (fields: Map<string, Type>) =
        if fields.IsEmpty then
            "no fields"
        else
            "fields " + String.Join(", ", fields |> Map.keys |> Seq.map (fun name -> $"'{name}'"))

    /// The type of one field, learning that the record has it where that is still open.
    let field level (target: SourceRange) (name: string) (range: SourceRange) kind =
        let extend () =
            let item = fresh level
            if require target [] (openRecord level [ name, item ]) kind then item else Type.Poison(List.ofSeq taint)
        match root kind with
        | Type.Poison ids -> broken ids
        | Type.Record(fields, tail) ->
            match Solve.record fields tail arena with
            | known, _ when known.ContainsKey name -> known[name]
            | _, Solve.Rest.Extendable -> extend ()
            | _, Solve.Rest.Broken -> Type.Poison(List.ofSeq taint)
            | known, (Solve.Rest.None | Solve.Rest.Fixed) ->
                Type.Poison [ report "T003" range $"field '{name}'" (describeFields known) [] ]
        | _ -> extend ()

    // ---- Uses

    let instantiate level id (scheme: Scheme) =
        let kind, arguments = Solve.instantiate level.Level scheme arena
        if not arguments.IsEmpty then instantiations[id] <- arguments
        match kind with
        | Type.Poison ids -> broken ids
        | _ -> kind

    let reference level id target =
        match target with
        | Reference.Broken ids -> broken ids
        | Reference.Global info -> instantiate level id info.Scheme
        | Reference.Local binding ->
            match entries.TryGetValue binding with
            | true, (Entry.General scheme | Entry.Declared scheme) -> instantiate level id scheme
            | true, Entry.Single kind ->
                (match root kind with
                 | Type.Poison ids -> broken ids
                 | _ -> kind)
            // Its pattern was already reported, and so was not read.
            | _ -> Type.Poison []

    /// Where an imported value was declared, for errors that come from its type.
    let declaredAt target =
        match target with
        | Reference.Global info ->
            Map.tryFind info.Name.Module context.Origins
            |> Option.bind (Map.tryFind (OriginKey.Value info.Name))
            |> Option.toList
        | _ -> []

    let literal level value =
        match value with
        | Literal.Number(Integer _) -> number level
        | Literal.Number(FloatingPoint _) -> float
        | Literal.String _ -> string
        | Literal.Character _ -> char

    let prepareAnnotation outer scope (binding: Binding<unit>) (scheme: Scheme) =
        let names = annotationNames binding
        let shared =
            scheme.Variables
            |> List.choose (fun variable ->
                Map.tryFind variable.Id names
                |> Option.bind (fun name -> Map.tryFind name scope.Names)
                |> Option.map (fun kind -> variable.Id, kind))
            |> Map.ofList
        let expected, own = Solve.skolemiseUsing scope.Level shared scheme arena
        let replacements = (shared, own) ||> List.fold (fun found (identifier, kind) -> Map.add identifier kind found)
        let nested =
            (scope.Names, Map.toList names)
            ||> List.fold (fun found (identifier, name) ->
                match Map.tryFind identifier replacements with
                | Some kind -> Map.add name kind found
                | None -> found)
        expected, { scope with Names = nested }, Solve.generalise outer.Level expected arena

    let openTopAnnotation scope (binding: Binding<unit>) (binder: Binder) (scheme: Scheme) =
        let expected, variables = Solve.skolemise scope.Level scheme arena
        quantifiers[binder.Id] <-
            variables
            |> List.choose (function
                | Type.Variable identifier -> Some identifier
                | _ -> None)
        let names = annotationNames binding
        let named =
            List.zip scheme.Variables variables
            |> List.map (fun (variable, kind) -> names[variable.Id], kind)
            |> Map.ofList
        expected, { scope with Names = named }

    let settleBinder outer problems (binder: Binder) =
        match entries[binder.Id] with
        | Entry.General _
        | Entry.Declared _ -> ()
        | Entry.Single _ when not (List.isEmpty problems) -> entries[binder.Id] <- Entry.Single(Type.Poison problems)
        | Entry.Single kind ->
            let general = Solve.generalise outer.Level kind arena
            entries[binder.Id] <- Entry.General general.Scheme
            quantifiers[binder.Id] <- general.Scheme.Variables |> List.map _.Id

    // ---- Patterns

    let rec pattern level (item: Pattern<unit>) expected =
        types[item.Id] <- expected
        let fits kind =
            if not (require item.Range [] expected kind) then types[item.Id] <- Type.Poison(List.ofSeq taint)
        let bind (binder: Binder) kind = entries[binder.Id] <- Entry.Single kind
        match item.Form with
        | PatternForm.Bind binder -> bind binder expected
        | PatternForm.Wildcard -> ()
        | PatternForm.Literal value ->
            // A whole number in a pattern is an Int, though in an expression it could be a Float.
            let kind =
                match value with
                | Literal.Number(Integer _) -> int
                | _ -> literal level value
            fits kind
        | PatternForm.Unit -> fits Type.Unit
        | PatternForm.Tuple items ->
            let kinds = items |> List.map (fun _ -> fresh level)
            fits (Type.Tuple kinds)
            List.iter2 (pattern level) items kinds
        | PatternForm.Nil -> fits (list (fresh level))
        | PatternForm.Cons(head, tail) ->
            let kind = fresh level
            fits (list kind)
            pattern level head kind
            pattern level tail (list kind)
        | PatternForm.Record fields ->
            for name, binder in fields do
                bind binder (field level item.Range name binder.Range expected)
        | PatternForm.Alias(inner, binder) ->
            bind binder expected
            pattern level inner expected
        | PatternForm.Constructor(info, arguments) ->
            let rec split count kind =
                match kind with
                | Type.Function(argument, rest) when count > 0 ->
                    let arguments, result = split (count - 1) rest
                    argument :: arguments, result
                | _ -> [], kind
            let kinds, result = split arguments.Length (instantiate level item.Id info.Scheme)
            fits result
            List.iter2 (pattern level) arguments kinds
        | PatternForm.Broken ids ->
            inherit' ids
            Solve.poison ids expected arena

    // ---- Expressions

    let rec check level (expr: Expr<unit>) expected =
        match expr.Form with
        | ExprForm.Infix _
        | ExprForm.If _ -> chain level expr expected
        | _ -> single level expr expected

    and chain level expr expected =
        // Long chains of operators and of `else if` nest deeply on one side, so they wait here and not on the stack.
        let waiting = Stack<Work>([ Work.Check(expr, expected) ])
        while waiting.Count > 0 do
            match waiting.Pop() with
            | Work.Settle(expr, expected, actual) ->
                types[expr.Id] <- actual
                require expr.Range [] expected actual |> ignore
            | Work.Check(expr, expected) ->
                match expr.Form with
                | ExprForm.Infix(operator, left, right) ->
                    let kind = reference level expr.Id operator.Function
                    let parameters, result = split level expr.Range 2 kind
                    waiting.Push(Work.Settle(expr, expected, result))
                    waiting.Push(Work.Check(right, parameters[1]))
                    waiting.Push(Work.Check(left, parameters[0]))
                | ExprForm.If(condition, yes, no) ->
                    types[expr.Id] <- expected
                    waiting.Push(Work.Check(no, expected))
                    waiting.Push(Work.Check(yes, expected))
                    waiting.Push(Work.Check(condition, bool))
                | _ -> single level expr expected

    and infer level expr =
        let kind = fresh level
        check level expr kind
        kind

    /// The parameters and result of something called with `count` arguments.
    and split level range count kind : Type list * Type =
        let parameters = ResizeArray<Type>()
        let mutable current = kind
        let mutable index = 0
        let notFunction () =
            let plural = if count = 1 then "1 argument" else $"{count} arguments"
            let id = report "T001" range $"function taking {plural}" (text kind) []
            parameters.Add(fresh level)
            current <- Type.Poison [ id ]
        while index < count do
            match root current with
            | Type.Function(argument, rest) ->
                parameters.Add argument
                current <- rest
            | Type.Poison _ as poison ->
                // The arguments are still checked, only not against anything.
                parameters.Add(fresh level)
                current <- poison
            | Type.Variable _ as variable ->
                let argument, rest = fresh level, fresh level
                match Solve.unify variable (Type.Function(argument, rest)) arena with
                | Ok() ->
                    parameters.Add argument
                    current <- rest
                | Error _ -> notFunction ()
            | _ -> notFunction ()
            index <- index + 1
        List.ofSeq parameters, current

    and single level expr expected =
        let settle actual =
            types[expr.Id] <- actual
            require expr.Range [] expected actual |> ignore
        match expr.Form with
        | ExprForm.Value target -> settle (reference level expr.Id target)
        | ExprForm.Literal value -> settle (literal level value)
        | ExprForm.Unit -> settle Type.Unit
        | ExprForm.Tuple items ->
            match root expected with
            | Type.Tuple kinds when kinds.Length = items.Length ->
                types[expr.Id] <- expected
                List.iter2 (check level) items kinds
            | _ -> settle (Type.Tuple(items |> List.map (infer level)))
        | ExprForm.List items ->
            match root expected with
            | Type.Named(name, [ item ]) when name = context.Primitives[Primitive.List] ->
                types[expr.Id] <- expected
                for part in items do
                    check level part item
            | _ ->
                let item = fresh level
                for part in items do
                    check level part item
                settle (list item)
        | ExprForm.Record fields ->
            let labels = fields |> List.map (fun (name, _) -> name.Value) |> Set.ofList
            let known =
                match root expected with
                | Type.Record(fields, tail) ->
                    match Solve.record fields tail arena with
                    | known, Solve.Rest.None when Set.ofSeq known.Keys = labels -> Some known
                    | _ -> None
                | _ -> None
            match known with
            | Some known ->
                types[expr.Id] <- expected
                for name, value in fields do
                    check level value known[name.Value]
            | None ->
                settle (
                    Type.Record(
                        fields |> List.map (fun (name, value) -> name.Value, infer level value) |> Map.ofList,
                        None
                    )
                )
        | ExprForm.Update(target, fields) ->
            // The target is written right after the opening brace, and its own range is not kept.
            let kind = reference level expr.Id target
            for name, value in fields do
                check level value (field level expr.Range name.Value name.Range kind)
            settle kind
        | ExprForm.Access(target, name) ->
            let kind = infer level target
            settle (field level target.Range name.Value name.Range kind)
        | ExprForm.Accessor name ->
            let item = fresh level
            settle (Type.Function(openRecord level [ name.Value, item ], item))
        | ExprForm.Negate inner ->
            let kind = number level
            check level inner kind
            settle kind
        | ExprForm.Apply(head, arguments) ->
            let kind = infer level head
            let parameters, result = split level head.Range arguments.Length kind
            let related =
                match head.Form with
                | ExprForm.Value target -> declaredAt target
                | _ -> []
            List.iter2 (fun argument parameter -> argument' level related argument parameter) arguments parameters
            settle result
        | ExprForm.Lambda(arguments, body) ->
            lambda level expr.Range arguments body expected (fun kind -> types[expr.Id] <- kind)
        | ExprForm.Let(groups, body) ->
            for item in groups do
                group level item
            types[expr.Id] <- expected
            check level body expected
        | ExprForm.Case(subject, branches) ->
            let kind = infer level subject
            types[expr.Id] <- expected
            for shape, body in branches do
                pattern level shape kind
                check level body expected
        | ExprForm.Infix _
        | ExprForm.If _ -> invalidOp "handled by the work list"

    /// Checks an argument, adding where the function came from to an error about the argument as a whole.
    and argument' level related (argument: Expr<unit>) expected =
        let before = diagnostics.Count
        check level argument expected
        if not (List.isEmpty related) then
            diagnostics.Amend(before, argument.Range, fun found -> { found with Related = found.Related @ related })

    and lambda level range arguments body expected record =
        // As many parameters as the expected type has are read from it, so that their uses are checked against it.
        let rec take (remaining: Pattern<unit> list) kind taken =
            match remaining with
            | [] -> Some(List.rev taken, kind)
            | _ :: rest ->
                match root kind with
                | Type.Function(argument, result) -> take rest result (argument :: taken)
                | Type.Variable _ ->
                    let argument, result = fresh level, fresh level
                    match Solve.unify kind (Type.Function(argument, result)) arena with
                    | Ok() -> take rest result (argument :: taken)
                    | Error _ -> None
                | _ -> None
        match take arguments expected [] with
        | Some(kinds, result) ->
            record expected
            List.iter2 (pattern level) arguments kinds
            check level body result
        | None ->
            let kinds = arguments |> List.map (fun _ -> fresh level)
            List.iter2 (pattern level) arguments kinds
            let actual = Arrows.make kinds (infer level body)
            record actual
            require range [] expected actual |> ignore

    // ---- Definitions

    and group outer (item: BindingGroup<unit>) =
        let enclosing = taint
        taint <- HashSet()
        let level = deeper outer
        let annotated = deeper level
        let usable (binding: Binding<unit>) = if binding.AnnotationProblems.IsEmpty then binding.Annotation else None
        let prepared = Dictionary<BindingId, Type * Scope>()
        let kinds =
            item.Bindings
            |> List.map (fun binding ->
                inherit' binding.AnnotationProblems
                match binding.Head, usable binding with
                | BindingHead.Function(binder, _), Some scheme ->
                    if outer.Level = 0 then
                        entries[binder.Id] <- Entry.Declared scheme
                    else
                        let expected, scope, general = prepareAnnotation outer annotated binding scheme
                        entries[binder.Id] <- Entry.General general.Scheme
                        quantifiers[binder.Id] <- general.Scheme.Variables |> List.map _.Id
                        prepared[binder.Id] <- expected, scope
                    Type.Unit
                | BindingHead.Function(binder, _), None ->
                    let kind = fresh level
                    entries[binder.Id] <- Entry.Single kind
                    kind
                | BindingHead.Destructure shape, _ ->
                    let kind = fresh level
                    pattern level shape kind
                    kind)
        for binding, kind in List.zip item.Bindings kinds do
            let scope =
                match binding.Head, usable binding with
                | BindingHead.Function(binder, arguments), Some scheme ->
                    let expected, scope =
                        if outer.Level <> 0 then
                            prepared[binder.Id]
                        else
                            openTopAnnotation annotated binding binder scheme
                    define scope arguments binding.Body expected
                    scope
                | BindingHead.Function(_, arguments), None ->
                    define level arguments binding.Body kind
                    level
                | BindingHead.Destructure _, _ ->
                    check level binding.Body kind
                    level
            for condition in binding.Conditions do
                condition.Result
                |> Option.iter (fun result -> entries[result.Id] <- Entry.Single types[binding.Body.Id])
                check scope condition.Body bool
        for binding in item.Bindings do
            match binding.Head with
            | BindingHead.Function(binder, _) -> settleBinder outer (List.ofSeq taint) binder
            | BindingHead.Destructure shape -> List.iter (settleBinder outer (List.ofSeq taint)) (binders shape)
        taint <- enclosing

    and define level arguments body expected =
        if arguments.IsEmpty then
            check level body expected
        else
            let rec walk (remaining: Pattern<unit> list) kind =
                match remaining with
                | [] -> check level body kind
                | argument :: rest ->
                    let parameter, result =
                        match root kind with
                        | Type.Function(parameter, result) -> parameter, result
                        | Type.Poison _ as poison -> fresh level, poison
                        | _ ->
                            let parameter, result = fresh level, fresh level
                            if require argument.Range [] kind (Type.Function(parameter, result)) then
                                parameter, result
                            else
                                fresh level, Type.Poison(List.ofSeq taint)
                    pattern level argument parameter
                    walk rest result
            walk arguments expected

    and binders shape : Binder list =
        match shape.Form with
        | PatternForm.Bind binder -> [ binder ]
        | PatternForm.Alias(inner, binder) -> binders inner @ [ binder ]
        | PatternForm.Tuple items
        | PatternForm.Constructor(_, items) -> List.collect binders items
        | PatternForm.Cons(head, tail) -> binders head @ binders tail
        | PatternForm.Record fields -> List.map snd fields
        | PatternForm.Wildcard
        | PatternForm.Literal _
        | PatternForm.Unit
        | PatternForm.Nil
        | PatternForm.Broken _ -> []

    /// An operator is always given both sides, so what it stands for must take two arguments.
    let operatorTargets () =
        for KeyValue(_, operator) in resolved.Operators do
            match operator.Function with
            | Reference.Local id ->
                let kind =
                    match entries[id] with
                    | Entry.General scheme
                    | Entry.Declared scheme -> fst (Solve.instantiate 1 scheme arena)
                    | Entry.Single kind -> kind
                match root kind with
                | Type.Poison _ -> ()
                | Type.Function(_, rest) when
                    (match root rest with
                     | Type.Function _
                     | Type.Poison _ -> true
                     | _ -> false)
                    ->
                    ()
                | kind ->
                    match Map.tryFind (OriginKey.Operator operator.Name) resolved.Origins with
                    | Some place -> report "T001" place.Range "function taking 2 arguments" (text kind) [] |> ignore
                    | None -> invalidOp $"no place is known for the operator {operator.Name.Name}"
            | _ -> ()

    // ---- Writing the answer into the tree

    let mutable final = id
    let typeOf id =
        match types.TryGetValue id with
        | true, kind -> final kind
        | _ -> Type.Poison []

    let rec finishPattern (item: Pattern<unit>) : Pattern<Type> =
        let form =
            match item.Form with
            | PatternForm.Bind binder -> PatternForm.Bind binder
            | PatternForm.Wildcard -> PatternForm.Wildcard
            | PatternForm.Literal value -> PatternForm.Literal value
            | PatternForm.Constructor(info, items) -> PatternForm.Constructor(info, List.map finishPattern items)
            | PatternForm.Unit -> PatternForm.Unit
            | PatternForm.Tuple items -> PatternForm.Tuple(List.map finishPattern items)
            | PatternForm.Nil -> PatternForm.Nil
            | PatternForm.Cons(head, tail) -> PatternForm.Cons(finishPattern head, finishPattern tail)
            | PatternForm.Record fields -> PatternForm.Record fields
            | PatternForm.Alias(inner, binder) -> PatternForm.Alias(finishPattern inner, binder)
            | PatternForm.Broken ids -> PatternForm.Broken ids
        { Id = item.Id; Range = item.Range; Type = typeOf item.Id; Form = form }

    let rec finish (expr: Expr<unit>) : Expr<Type> =
        let make (source: Expr<unit>) form : Expr<Type> = {
            Id = source.Id
            Range = source.Range
            Type = typeOf source.Id
            Form = form
        }
        match expr.Form with
        | ExprForm.Infix _
        | ExprForm.If _ ->
            // Down the tree into a list, then back along it, so that depth costs no stack.
            let visited = ResizeArray<struct (Expr<unit> * Expr<Type> voption)>()
            let pending = Stack<Expr<unit>>([ expr ])
            while pending.Count > 0 do
                let item = pending.Pop()
                match item.Form with
                | ExprForm.Infix(_, left, right) ->
                    visited.Add(struct (item, ValueNone))
                    pending.Push right
                    pending.Push left
                | ExprForm.If(condition, yes, no) ->
                    visited.Add(struct (item, ValueNone))
                    pending.Push no
                    pending.Push yes
                    pending.Push condition
                | _ -> visited.Add(struct (item, ValueSome(finish item)))
            let built = Stack<Expr<Type>>()
            for index in visited.Count - 1 .. -1 .. 0 do
                let struct (item, leaf) = visited[index]
                match leaf, item.Form with
                | ValueSome leaf, _ -> built.Push leaf
                | ValueNone, ExprForm.Infix(operator, _, _) ->
                    let left = built.Pop()
                    built.Push(make item (ExprForm.Infix(operator, left, built.Pop())))
                | ValueNone, _ ->
                    let condition = built.Pop()
                    let yes = built.Pop()
                    built.Push(make item (ExprForm.If(condition, yes, built.Pop())))
            built.Pop()
        | ExprForm.Value target -> make expr (ExprForm.Value target)
        | ExprForm.Literal value -> make expr (ExprForm.Literal value)
        | ExprForm.Unit -> make expr ExprForm.Unit
        | ExprForm.Accessor name -> make expr (ExprForm.Accessor name)
        | ExprForm.Tuple items -> make expr (ExprForm.Tuple(List.map finish items))
        | ExprForm.List items -> make expr (ExprForm.List(List.map finish items))
        | ExprForm.Record fields ->
            make expr (ExprForm.Record(fields |> List.map (fun (name, value) -> name, finish value)))
        | ExprForm.Update(target, fields) ->
            make expr (ExprForm.Update(target, fields |> List.map (fun (name, value) -> name, finish value)))
        | ExprForm.Access(target, name) -> make expr (ExprForm.Access(finish target, name))
        | ExprForm.Apply(head, arguments) -> make expr (ExprForm.Apply(finish head, List.map finish arguments))
        | ExprForm.Negate inner -> make expr (ExprForm.Negate(finish inner))
        | ExprForm.Lambda(arguments, body) -> make expr (ExprForm.Lambda(List.map finishPattern arguments, finish body))
        | ExprForm.Let(groups, body) -> make expr (ExprForm.Let(List.map finishGroup groups, finish body))
        | ExprForm.Case(subject, branches) ->
            make
                expr
                (ExprForm.Case(
                    finish subject,
                    branches |> List.map (fun (shape, body) -> finishPattern shape, finish body)
                ))

    and finishGroup (item: BindingGroup<unit>) : BindingGroup<Type> = {
        Recursive = item.Recursive
        Bindings =
            item.Bindings
            |> List.map (fun binding -> {
                Id = binding.Id
                Range = binding.Range
                Body = finish binding.Body
                Annotation = binding.Annotation
                AnnotationProblems = binding.AnnotationProblems
                SourceAnnotation = binding.SourceAnnotation
                Conditions =
                    binding.Conditions
                    |> List.map (fun condition -> {
                        Kind = condition.Kind
                        Range = condition.Range
                        Result = condition.Result
                        Body = finish condition.Body
                    })
                Head =
                    match binding.Head with
                    | BindingHead.Function(binder, arguments) ->
                        BindingHead.Function(binder, List.map finishPattern arguments)
                    | BindingHead.Destructure shape -> BindingHead.Destructure(finishPattern shape)
            })
    }

    member _.Run() : StageResult<Candidate> =
        for item in resolved.Groups do
            group { Level = 0; Names = Map.empty } item
        operatorTargets ()
        final <- Solve.finish arena
        let schemes = Dictionary<BindingId, Scheme>(entries.Count)
        for KeyValue(id, entry) in entries do
            schemes[id] <-
                match entry with
                | Entry.Declared scheme -> scheme
                | Entry.General scheme -> { scheme with Body = final scheme.Body }
                | Entry.Single kind -> { Variables = []; Body = final kind }
        for id in Array.ofSeq instantiations.Keys do
            instantiations[id] <- List.map final instantiations[id]
        {
            Value = {
                Resolved = resolved
                Groups = List.map finishGroup resolved.Groups
                Variables = Solve.variables arena
                Schemes = schemes
                Quantifiers = quantifiers
                Instantiations = instantiations
                Unknowns = Set.ofSeq unknowns
            }
            Diagnostics = diagnostics.All
        }

let run resolved = Inference(resolved).Run()
