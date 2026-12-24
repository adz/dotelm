/// The only interpretation of checked Elm for proof questions. Backends supply scalar algebra, not Elm semantics.
module internal DotElm.Compiler.ChecksTranslate

open System
open System.Collections.Generic
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.ChecksOutcome

exception Unknown of GlobalName * Site * Reason
exception Limitation of Reason

type Algebra<'boolean, 'integer> = {
    True: 'boolean
    False: 'boolean
    Integer: int64 -> 'integer
    And: 'boolean -> 'boolean -> 'boolean
    Or: 'boolean -> 'boolean -> 'boolean
    Not: 'boolean -> 'boolean
    Xor: 'boolean -> 'boolean -> 'boolean
    BooleanChoice: 'boolean -> 'boolean -> 'boolean -> 'boolean
    IntegerChoice: 'boolean -> 'integer -> 'integer -> 'integer
    Add: 'integer -> 'integer -> 'integer * 'boolean
    Subtract: 'integer -> 'integer -> 'integer * 'boolean
    Multiply: 'integer -> 'integer -> 'integer * 'boolean
    Divide: 'integer -> 'integer -> 'integer * 'boolean
    /// The divisor, then the number, as Elm writes them.
    Remainder: 'integer -> 'integer -> 'integer * 'boolean
    Modulo: 'integer -> 'integer -> 'integer * 'boolean
    EqualInteger: 'integer -> 'integer -> 'boolean
    Less: 'integer -> 'integer -> 'boolean
    FreshBoolean: unit -> 'boolean
    FreshInteger: unit -> 'integer
    InputBoolean: int -> 'boolean
    InputInteger: int -> 'integer
    Certainly: 'boolean -> 'boolean -> bool option
    Assume: 'boolean -> unit
    Check: unit -> unit
    LimitReason: exn -> Reason option
}

/// A proved check about a function f, used where a proof applies Predicate to an opaque result of f: Body is the
/// check over its parameters and that result, true for every value (an implication from the check's assumptions).
type Lemma = {
    Name: GlobalName
    /// For each parameter of Body before the result: the m-th fixed value (Choice1Of2 m) or the i-th argument of
    /// the call of f (Choice2Of2 i).
    Order: Choice<int, int> list
    Predicate: GlobalName
    /// Where Predicate takes the result, and for each fixed value its position among Predicate's arguments.
    ResultAt: int
    FixedAt: int list
    Body: Expr
}

/// How a function that calls itself goes down one argument: which one, and whether it can never fault.
type Walk = { Argument: int; IsTotal: bool }

type Context = {
    Definitions: Map<GlobalName, Definition>
    Types: Map<GlobalName, TypeDefinition>
    Trusted: Set<string>
    Reviewed: Set<string>
    Opaque: Set<GlobalName>
    Contracts: Map<GlobalName, (Expr * Expr) list>
    InputRules: Map<Type, Expr list>
    /// Predicates that are total and never fault (ChecksInduction.facts). Applied to an opaque value, one is an
    /// unknown but consistent Bool, and a value of a type with no model is opaque.
    Facts: Set<GlobalName>
    /// Functions that walk down one argument, such as a list, to its end (ChecksInduction.walks).
    Walks: Map<GlobalName, Walk>
    /// This is a step of a proof by induction or by cases. What breaks a step is never shown as an example.
    IsStep: bool
    /// Proved lemmas by the function whose result they speak about.
    Lemmas: Map<GlobalName, Lemma list>
    /// Only ends a proof that takes very long.
    Clock: Elapsed.Elapsed
}

let context definitions : Context = {
    Definitions = definitions
    Types = Map.empty
    Trusted = Set.empty
    Reviewed = Set.empty
    Opaque = Set.empty
    Contracts = Map.empty
    InputRules = Map.empty
    Facts = Set.empty
    Walks = Map.empty
    IsStep = false
    Lemmas = Map.empty
    Clock = Elapsed.live
}

[<RequireQualifiedAccess>]
type private LiteralValue =
    | Float of significand: bigint * exponent: bigint
    | Character of int
    | Text of string

type private Value<'boolean, 'integer> =
    | Number of 'integer
    | Boolean of 'boolean
    | Unit
    | Product of Value<'boolean, 'integer> list
    | Record of Map<string, Value<'boolean, 'integer>>
    | Case of Constructor * Value<'boolean, 'integer> list
    | List of Value<'boolean, 'integer> list
    | Cons of Value<'boolean, 'integer> * Value<'boolean, 'integer>
    | Choice of 'boolean * Value<'boolean, 'integer> * Value<'boolean, 'integer>
    | Opaque of int
    | Literal of LiteralValue
    | Function of int * (Value<'boolean, 'integer> list -> Value<'boolean, 'integer> * 'boolean)

type Question<'boolean> = { Violation: 'boolean; HasFunctionInputs: bool }

// Per-question caches must never carry path-dependent values into a different proof.
// Bound recursion and bit blasting independently of the backend's own budget.
let private maximumWork = 20000
let private maximumDepth = 128
let private maximumCompared = 2000000
let private maximumInputBits = 4096
let private integerWidth = 64

type private Translation<'boolean, 'integer>(solver: Algebra<'boolean, 'integer>, context: Context, root: Definition) =
    let alwaysTrue, alwaysFalse = solver.True, solver.False
    let mutable currentPlace = root.Name, root.Body.Site
    let mutable workUsed, evaluationDepth, nextOpaque, compared = 0, 0, 0, 0
    let mutable pathCondition = alwaysTrue
    let mutable contractsBeingOpened = Set.empty
    /// The paths on which a value was taken for impossible. The question asks whether one of them can be followed.
    let mutable takenAsImpossible = alwaysFalse
    /// The unknown lists by the type of their items, and what those are that a proof has looked at.
    let listsOf, openedLists = Dictionary<int, Type>(), Dictionary<int, Value<'boolean, 'integer>>()
    let globalValues = Dictionary<GlobalName * Type list, Value<'boolean, 'integer> * 'boolean>()
    /// The call of a contract that each opaque result came from, for lemmas about it.
    let produced = Dictionary<int, GlobalName * Value<'boolean, 'integer> list>()
    let mutable instantiating = false
    let evaluatedCalls = ResizeArray<GlobalName * Value<'boolean, 'integer> list * Value<'boolean, 'integer>>()
    let incomplete reason = let name, site = currentPlace in raise (Unknown(name, site, reason))
    let unknown detail = incomplete (Reason.Unsupported detail)
    let countWork () =
        workUsed <- workUsed + 1
        if workUsed > maximumWork then unknown "symbolic evaluation exceeds the 20000-step bound"
    let under condition evaluate =
        let previousPath = pathCondition
        pathCondition <- condition
        try
            evaluate ()
        finally
            pathCondition <- previousPath
    let sameScalar left right = Unchecked.equals left right
    let rec identical left right =
        // Values that share their parts are small in memory and can still be too large to walk.
        compared <- compared + 1
        if compared > maximumCompared then unknown "comparing these values exceeds the 2000000-part bound"
        match left, right with
        | Number left, Number right -> sameScalar left right
        | Boolean left, Boolean right -> sameScalar left right
        | Unit, Unit -> true
        | Product left, Product right
        | List left, List right -> left.Length = right.Length && List.forall2 identical left right
        | Cons(leftHead, leftTail), Cons(rightHead, rightTail) ->
            identical leftHead rightHead && identical leftTail rightTail
        | Record left, Record right ->
            (Map.keys left |> Seq.toList) = (Map.keys right |> Seq.toList)
            && Map.forall (fun label value -> identical value right[label]) left
        | Case(left, leftFields), Case(right, rightFields) ->
            left.Type = right.Type
            && left.Index = right.Index
            && leftFields.Length = rightFields.Length
            && List.forall2 identical leftFields rightFields
        | Choice(leftCondition, leftTrue, leftFalse), Choice(rightCondition, rightTrue, rightFalse) ->
            sameScalar leftCondition rightCondition && identical leftTrue rightTrue && identical leftFalse rightFalse
        | Opaque left, Opaque right -> left = right
        | Literal left, Literal right -> left = right
        | _ -> false
    let areIdentical left right =
        countWork ()
        identical left right
    let chooseValue condition whenTrue whenFalse =
        match solver.Certainly alwaysTrue condition with
        | Some true -> whenTrue
        | Some false -> whenFalse
        | None when identical whenTrue whenFalse -> whenTrue
        | None ->
            match whenTrue, whenFalse with
            | Number whenTrue, Number whenFalse -> Number(solver.IntegerChoice condition whenTrue whenFalse)
            | Boolean whenTrue, Boolean whenFalse -> Boolean(solver.BooleanChoice condition whenTrue whenFalse)
            | _ -> Choice(condition, whenTrue, whenFalse)
    let rec restrictValue condition value =
        match value with
        | Choice(choiceCondition, whenTrue, whenFalse) ->
            countWork ()
            match solver.Certainly condition choiceCondition with
            | Some true -> restrictValue condition whenTrue
            | Some false -> restrictValue condition whenFalse
            | None ->
                chooseValue
                    choiceCondition
                    (restrictValue (solver.And condition choiceCondition) whenTrue)
                    (restrictValue (solver.And condition (solver.Not choiceCondition)) whenFalse)
        | _ -> value
    let expectBoolean =
        function
        | Boolean value -> value
        | _ -> unknown "a non-Bool condition is not modelled"
    let expectNumber =
        function
        | Number value -> value
        | _ -> unknown "non-Int arithmetic is not modelled"
    let rec mapChoices transform value =
        match restrictValue pathCondition value with
        | Choice(condition, whenTrue, whenFalse) ->
            chooseValue
                condition
                (under (solver.And pathCondition condition) (fun () -> mapChoices transform whenTrue))
                (under (solver.And pathCondition (solver.Not condition)) (fun () -> mapChoices transform whenFalse))
        | value -> transform value
    let equalDistinctLiterals left right =
        match left, right with
        | LiteralValue.Float _, _
        | _, LiteralValue.Float _ -> unknown "equality of different Float literals is not modelled"
        | _ -> alwaysFalse
    let freshOpaque () =
        nextOpaque <- nextOpaque + 1
        Opaque nextOpaque
    /// A list of which nothing is known. It is opened when a question about it comes up.
    let unknownList item =
        nextOpaque <- nextOpaque + 1
        listsOf[nextOpaque] <- item
        Opaque nextOpaque
    let rec arbitraryValue active kind =
        match kind with
        | kind when kind = ChecksInput.intType -> Number(solver.FreshInteger())
        | kind when kind = ChecksInput.boolType -> Boolean(solver.FreshBoolean())
        | Type.Unit -> Unit
        | Type.Tuple items -> Product(List.map (arbitraryValue active) items)
        | Type.Record(fields, None) -> Record(Map.map (fun _ -> arbitraryValue active) fields)
        | Type.Named(name, [ item ]) when Language.primitive name = Some Primitive.List -> unknownList item
        | Type.Named(name, _) when Language.primitive name = Some Primitive.String -> freshOpaque ()
        | Type.Named(name, instantiation) when not (Set.contains kind active) ->
            match Map.tryFind name context.Types with
            | Some definition when not definition.Cases.IsEmpty ->
                let choices =
                    definition.Cases
                    |> List.map (fun (constructor, fields) ->
                        Case(
                            constructor,
                            List.map
                                (Types.instantiate definition.Parameters instantiation
                                 >> arbitraryValue (Set.add kind active))
                                fields
                        ))
                let rec select =
                    function
                    | [ value ] -> value
                    | head :: tail -> chooseValue (solver.FreshBoolean()) head (select tail)
                    | [] -> unknown "abstract result has no finite constructors"
                select choices
            | _ when not context.Facts.IsEmpty -> freshOpaque ()
            | _ -> unknown "abstract result has no established symbolic model"
        | _ -> unknown "recursive or function-valued abstract results have no established symbolic model"
    /// What an unknown list is when a proof looks at it: empty, or a first item and another unknown list. It stays that
    /// for the whole question.
    let opened value =
        match value with
        | Opaque id when listsOf.ContainsKey id ->
            match openedLists.TryGetValue id with
            | true, known -> known
            | _ ->
                let item = listsOf[id]
                let filled = Cons(arbitraryValue Set.empty item, unknownList item)
                let known = chooseValue (solver.FreshBoolean()) (List []) filled
                openedLists[id] <- known
                known
        | value -> value
    let rec equalValues left right =
        countWork ()
        let left, right = restrictValue pathCondition left, restrictValue pathCondition right
        if areIdentical left right then
            alwaysTrue
        else
            match left, right with
            | Choice(condition, whenTrue, whenFalse), right ->
                solver.BooleanChoice
                    condition
                    (under (solver.And pathCondition condition) (fun () -> equalValues whenTrue right))
                    (under (solver.And pathCondition (solver.Not condition)) (fun () -> equalValues whenFalse right))
            | left, Choice(condition, whenTrue, whenFalse) ->
                solver.BooleanChoice
                    condition
                    (under (solver.And pathCondition condition) (fun () -> equalValues left whenTrue))
                    (under (solver.And pathCondition (solver.Not condition)) (fun () -> equalValues left whenFalse))
            | Number left, Number right -> solver.EqualInteger left right
            | Boolean left, Boolean right -> solver.Not(solver.Xor left right)
            | Product left, Product right
            | List left, List right ->
                if left.Length <> right.Length then
                    alwaysFalse
                else
                    List.fold2 (fun holds left right -> solver.And holds (equalValues left right)) alwaysTrue left right
            | Cons(leftHead, leftTail), Cons(rightHead, rightTail) ->
                solver.And (equalValues leftHead rightHead) (equalValues leftTail rightTail)
            | Cons(head, tail), List(otherHead :: otherTail)
            | List(otherHead :: otherTail), Cons(head, tail) ->
                solver.And (equalValues head otherHead) (equalValues tail (List otherTail))
            | Cons _, List []
            | List [], Cons _ -> alwaysFalse
            | Record left, Record right ->
                if (Map.keys left |> Seq.toList) <> (Map.keys right |> Seq.toList) then
                    alwaysFalse
                else
                    Map.fold
                        (fun holds label value -> solver.And holds (equalValues value right[label]))
                        alwaysTrue
                        left
            | Case(left, leftFields), Case(right, rightFields) ->
                if left.Type <> right.Type || left.Index <> right.Index then
                    alwaysFalse
                else
                    List.fold2
                        (fun holds left right -> solver.And holds (equalValues left right))
                        alwaysTrue
                        leftFields
                        rightFields
            | Opaque id, (List _ | Cons _) when listsOf.ContainsKey id -> equalValues (opened left) right
            | (List _ | Cons _), Opaque id when listsOf.ContainsKey id -> equalValues left (opened right)
            | Opaque _, Opaque _ ->
                unknown "equality of different opaque evaluations is unknown; compare observable data instead"
            | Literal left, Literal right -> equalDistinctLiterals left right
            | Function _, _
            | _, Function _ -> unknown "equality on functions is not modelled"
            | _ -> unknown "equality on these data values is not modelled"
    let rec applyPrimitive view arguments =
        let arguments = List.map (restrictValue pathCondition) arguments
        match
            arguments
            |> List.tryFindIndex (function
                | Choice _ -> true
                | _ -> false)
        with
        | Some index ->
            match arguments[index] with
            | Choice(condition, whenTrue, whenFalse) ->
                let whenTrue, trueNeverFaults =
                    under (solver.And pathCondition condition) (fun () ->
                        applyPrimitive view (List.updateAt index whenTrue arguments))
                let whenFalse, falseNeverFaults =
                    under (solver.And pathCondition (solver.Not condition)) (fun () ->
                        applyPrimitive view (List.updateAt index whenFalse arguments))
                chooseValue condition whenTrue whenFalse,
                solver.BooleanChoice condition trueNeverFaults falseNeverFaults
            | _ -> unknown "primitive choice was not a choice"
        | None ->
            match Map.tryFind view ChecksPrimitives.byView, arguments with
            | Some ChecksPrimitives.Operation.Add, [ left; right ] ->
                let value, neverFaults = solver.Add (expectNumber left) (expectNumber right)
                Number value, neverFaults
            | Some ChecksPrimitives.Operation.Subtract, [ left; right ] ->
                let value, neverFaults = solver.Subtract (expectNumber left) (expectNumber right)
                Number value, neverFaults
            | Some ChecksPrimitives.Operation.Multiply, [ left; right ] ->
                let value, neverFaults = solver.Multiply (expectNumber left) (expectNumber right)
                Number value, neverFaults
            | Some ChecksPrimitives.Operation.Divide, [ left; right ] ->
                let value, neverFaults = solver.Divide (expectNumber left) (expectNumber right)
                Number value, neverFaults
            | Some ChecksPrimitives.Operation.Remainder, [ divisor; number ] ->
                let value, neverFaults = solver.Remainder (expectNumber divisor) (expectNumber number)
                Number value, neverFaults
            | Some ChecksPrimitives.Operation.Modulo, [ divisor; number ] ->
                let value, neverFaults = solver.Modulo (expectNumber divisor) (expectNumber number)
                Number value, neverFaults
            | Some ChecksPrimitives.Operation.Not, [ value ] -> Boolean(solver.Not(expectBoolean value)), alwaysTrue
            | Some ChecksPrimitives.Operation.And, [ left; right ] ->
                Boolean(solver.And (expectBoolean left) (expectBoolean right)), alwaysTrue
            | Some ChecksPrimitives.Operation.Or, [ left; right ] ->
                Boolean(solver.Or (expectBoolean left) (expectBoolean right)), alwaysTrue
            | Some ChecksPrimitives.Operation.Xor, [ left; right ] ->
                Boolean(solver.Xor (expectBoolean left) (expectBoolean right)), alwaysTrue
            | Some ChecksPrimitives.Operation.Equal, [ left; right ] -> Boolean(equalValues left right), alwaysTrue
            | Some ChecksPrimitives.Operation.NotEqual, [ left; right ] ->
                Boolean(solver.Not(equalValues left right)), alwaysTrue
            | Some(ChecksPrimitives.Operation.Compare(reverseArguments, isInclusive)), [ left; right ] ->
                let left, right = expectNumber left, expectNumber right
                let isLess = if reverseArguments then solver.Less right left else solver.Less left right
                Boolean(if isInclusive then solver.Not isLess else isLess), alwaysTrue
            | Some ChecksPrimitives.Operation.Cons, [ head; List tail ] -> List(head :: tail), alwaysTrue
            | Some ChecksPrimitives.Operation.Cons, [ head; tail ] -> Cons(head, tail), alwaysTrue
            | _ -> unknown $"symbolic operation {view} is not modelled"
    let rec applyFunction head arguments =
        match restrictValue pathCondition head with
        | Choice(condition, whenTrue, whenFalse) ->
            let whenTrue, trueNeverFaults =
                under (solver.And pathCondition condition) (fun () -> applyFunction whenTrue arguments)
            let whenFalse, falseNeverFaults =
                under (solver.And pathCondition (solver.Not condition)) (fun () -> applyFunction whenFalse arguments)
            chooseValue condition whenTrue whenFalse, solver.BooleanChoice condition trueNeverFaults falseNeverFaults
        | head when List.isEmpty arguments -> head, alwaysTrue
        | Function(arity, evaluate) when arguments.Length < arity ->
            Function(arity - arguments.Length, fun remaining -> evaluate (arguments @ remaining)), alwaysTrue
        | Function(arity, evaluate) ->
            let value, neverFaults = evaluate (List.take arity arguments)
            let result, restNeverFaults = applyFunction value (List.skip arity arguments)
            result, solver.And neverFaults restNeverFaults
        | _ -> unknown "application is not modelled"
    /// Any value, where a list is empty or has a first item and a rest of which nothing is known.
    let anyOpened kind =
        match kind with
        | Type.Named(name, [ item ]) when Language.primitive name = Some Primitive.List -> unknownList item |> opened
        | kind -> arbitraryValue Set.empty kind
    /// Whether this path can be followed becomes part of the question.
    let notePathAsImpossible () = takenAsImpossible <- solver.Or takenAsImpossible pathCondition
    /// The part of a value that has no such part, which a path can only ask for when it cannot be followed. A list is
    /// empty, so that a walk over it ends. That is right only if the path is impossible, so the question asks that too.
    let impossiblePart target =
        match target with
        | Type.Named(name, _) when Language.primitive name = Some Primitive.List ->
            notePathAsImpossible ()
            List []
        | _ ->
            try
                arbitraryValue Set.empty target
            with Unknown _ ->
                freshOpaque ()
    let project target value step =
        let rec projectChoice isInsideChoice value =
            match restrictValue pathCondition value with
            | Choice(condition, whenTrue, whenFalse) ->
                chooseValue
                    condition
                    (under (solver.And pathCondition condition) (fun () -> projectChoice true whenTrue))
                    (under (solver.And pathCondition (solver.Not condition)) (fun () -> projectChoice true whenFalse))
            | value ->
                let at index fields =
                    List.tryItem index fields |> Option.defaultWith (fun () -> unknown "projection has no such field")
                match value, step with
                | Product fields, Step.Item index -> at index fields
                | Record fields, Step.Label label ->
                    fields |> Map.tryFind label |> Option.defaultWith (fun () -> unknown "projection has no such label")
                | Case(constructor, fields), Step.Argument(expected, index) when
                    constructor.Type = expected.Type && constructor.Index = expected.Index
                    ->
                    at index fields
                | List(head :: _), Step.Head
                | Cons(head, _), Step.Head -> head
                | List(_ :: tail), Step.Tail -> List tail
                | Cons(_, tail), Step.Tail -> tail
                | Opaque id, (Step.Head | Step.Tail) when listsOf.ContainsKey id ->
                    projectChoice isInsideChoice (opened value)
                | _ when isInsideChoice -> impossiblePart target
                | _ -> unknown "projection is not established on this path"
        projectChoice false value
    let rec readPlace subject =
        function
        | Place.Subject -> subject
        | Place.Part(parent, step, kind) -> project kind (readPlace subject parent) step
    let fromConstant =
        function
        | Constant.Number(Integer value) when value >= bigint Int64.MinValue && value <= bigint Int64.MaxValue ->
            Number(solver.Integer(int64 value))
        | Constant.Number(FloatingPoint(significand, exponent)) -> Literal(LiteralValue.Float(significand, exponent))
        | Constant.Bool value -> Boolean(if value then alwaysTrue else alwaysFalse)
        | Constant.Char rune -> Literal(LiteralValue.Character rune.Value)
        | Constant.String text -> Literal(LiteralValue.Text text)
        | Constant.Unit -> Unit
        | Constant.Number(Integer _) -> unknown "literal is outside signed 64-bit Int"
    let evaluateCall name (arguments: Value<'boolean, 'integer> list) evaluate =
        match
            evaluatedCalls
            |> Seq.tryPick (fun (previousName, previousArguments, result) ->
                if
                    previousName = name
                    && previousArguments.Length = arguments.Length
                    && List.forall2 areIdentical previousArguments arguments
                then
                    Some result
                else
                    None)
        with
        | Some result -> result
        | None ->
            let result = evaluate ()
            for previousName, previousArguments, previousResult in evaluatedCalls do
                if previousName = name then
                    // Congruence is a global property of the function, so compare the
                    // arguments and results without narrowing them by the path that
                    // happened to reach this call.
                    // When the arguments or results cannot be compared (two opaque values), the call is simply
                    // not tied to the earlier one: a missing assumption never proves anything false.
                    try
                        let argumentsEqual =
                            under alwaysTrue (fun () ->
                                List.fold2
                                    (fun holds left right -> solver.And holds (equalValues left right))
                                    alwaysTrue
                                    previousArguments
                                    arguments)
                        let resultsEqual = under alwaysTrue (fun () -> equalValues previousResult result)
                        solver.Assume(solver.Or (solver.Not argumentsEqual) resultsEqual)
                    with Unknown _ ->
                        ()
            evaluatedCalls.Add(name, arguments, result)
            result
    let evaluateAll evaluate expressions =
        let results = List.map evaluate expressions
        List.map fst results,
        List.fold (fun neverFaults (_, nextNeverFaults) -> solver.And neverFaults nextNeverFaults) alwaysTrue results
    let rec patternMatches test value =
        match restrictValue pathCondition value with
        | Choice(condition, whenTrue, whenFalse) ->
            solver.Or
                (solver.And
                    condition
                    (under (solver.And pathCondition condition) (fun () -> patternMatches test whenTrue)))
                (solver.And
                    (solver.Not condition)
                    (under (solver.And pathCondition (solver.Not condition)) (fun () -> patternMatches test whenFalse)))
        | Case(constructor, _) ->
            match test with
            | Test.Case expected when constructor.Type = expected.Type && constructor.Index = expected.Index ->
                alwaysTrue
            | _ -> alwaysFalse
        | List items ->
            match test with
            | Test.Nil when items.IsEmpty -> alwaysTrue
            | Test.Cons when not items.IsEmpty -> alwaysTrue
            | _ -> alwaysFalse
        | Cons _ ->
            match test with
            | Test.Cons -> alwaysTrue
            | _ -> alwaysFalse
        | Opaque id as value when listsOf.ContainsKey id -> patternMatches test (opened value)
        | value ->
            match test with
            | Test.Constant constant -> equalValues (fromConstant constant) value
            | _ -> unknown "pattern test is not modelled"
    let bindArguments (environment: Map<Local, Value<'boolean, 'integer>>) (parameters: Parameter list) arguments =
        List.fold2
            (fun environment (parameter: Parameter) value -> Map.add parameter.Local value environment)
            environment
            parameters
            arguments
    let rec evaluate
        (name: GlobalName)
        (environment: Map<Local, Value<'boolean, 'integer>>)
        (expression: Expr)
        : Value<'boolean, 'integer> * 'boolean =
        currentPlace <- name, expression.Site
        countWork ()
        if evaluationDepth >= maximumDepth then
            unknown "symbolic evaluation has no established bound (128 levels / 20000 steps)"
        solver.Check()
        evaluationDepth <- evaluationDepth + 1
        try
            evaluateForm name environment expression
        finally
            evaluationDepth <- evaluationDepth - 1

    and evaluateForm
        (name: GlobalName)
        (environment: Map<Local, Value<'boolean, 'integer>>)
        (expression: Expr)
        : Value<'boolean, 'integer> * 'boolean =
        let inner = evaluate name environment
        let evaluateAll = evaluateAll inner
        match expression.Form with
        | Form.Constant value -> fromConstant value, alwaysTrue
        | Form.Local(local, _) -> environment[local], alwaysTrue
        | Form.Global(callee, _) when context.Contracts.ContainsKey callee ->
            let arguments, result = Arrows.split expression.Type
            Function(arguments.Length, evaluateContract callee result), alwaysTrue
        | Form.Global(callee, instantiation) -> evaluateGlobal callee instantiation
        | Form.External(view, _) -> evaluateExternal name view expression.Type, alwaysTrue
        | Form.Constructor(constructor, _) ->
            if constructor.Arity = 0 then
                Case(constructor, []), alwaysTrue
            else
                Function(constructor.Arity, fun values -> Case(constructor, values), alwaysTrue), alwaysTrue
        | Form.Lambda(parameters, body) ->
            Function(parameters.Length, fun values -> evaluate name (bindArguments environment parameters values) body),
            alwaysTrue
        | Form.Apply({ Form = Form.Global(fact, _) }, arguments) when context.Facts.Contains fact ->
            let values, argumentsNeverFault = evaluateAll arguments
            let value, applicationNeverFaults = evaluateFact fact values
            value, solver.And argumentsNeverFault applicationNeverFaults
        | Form.Apply({ Form = Form.Global(callee, _) } as head, arguments) when isWalk callee arguments ->
            let values, argumentsNeverFault = evaluateAll arguments
            let value, applicationNeverFaults = evaluateWalk context.Walks[callee] callee head expression.Type values
            value, solver.And argumentsNeverFault applicationNeverFaults
        | Form.Apply(head, arguments) ->
            let head, headNeverFaults = inner head
            let arguments, argumentsNeverFault = evaluateAll arguments
            let value, applicationNeverFaults = applyFunction head arguments
            value, solver.And headNeverFaults (solver.And argumentsNeverFault applicationNeverFaults)
        | Form.If(condition, whenTrue, whenFalse) -> evaluateConditional inner condition whenTrue whenFalse
        | Form.Negate target ->
            let value, targetNeverFaults = inner target
            let result, negationNeverFaults = solver.Subtract (solver.Integer 0L) (expectNumber value)
            Number result, solver.And targetNeverFaults negationNeverFaults
        | Form.Tuple items -> let values, neverFaults = evaluateAll items in Product values, neverFaults
        | Form.List items -> let values, neverFaults = evaluateAll items in List values, neverFaults
        | Form.Record fields ->
            let values, neverFaults = evaluateAll (List.map snd fields)
            Record(Map.ofList (List.zip (List.map fst fields) values)), neverFaults
        | Form.Update(target, fields) -> evaluateUpdate inner target fields
        | Form.Part(target, step) ->
            let value, neverFaults = inner target in project expression.Type value step, neverFaults
        | Form.Let(group, body) -> evaluateBindings name environment group body
        | Form.Match(subject, tree, branches) -> evaluateMatch name environment expression.Type subject tree branches

    /// A function that is not Elm: what it gives, when a proof knows it.
    and evaluateExternal (name: GlobalName) view kind =
        let arguments, result = Arrows.split kind
        let isOpaque =
            match result with
            | Type.Named(name, _) -> context.Opaque.Contains name
            | _ -> false
        let call answer = Function(arguments.Length, answer)
        if context.Trusted.Contains view then
            match Map.tryFind view ChecksPrimitives.byView with
            | Some ChecksPrimitives.Operation.AnyResult ->
                let called = { name with Name = view }
                call (fun values -> evaluateCall called values (fun () -> arbitraryValue Set.empty result), alwaysTrue)
            | _ -> call (applyPrimitive view)
        elif context.Reviewed.Contains view && isOpaque then
            if arguments.IsEmpty then freshOpaque () else call (fun _ -> freshOpaque (), alwaysTrue)
        else
            call (applyPrimitive view)

    /// A fact applied to an opaque value is an unknown but consistent Bool; any other call runs as written.
    and evaluateFact fact (values: Value<'boolean, 'integer> list) =
        let isOpaque =
            function
            | Opaque _ -> true
            | _ -> false
        // A choice between values is split first, so each side that is opaque gets its own consistent answer.
        let rec applyFact (values: Value<'boolean, 'integer> list) =
            if List.exists isOpaque values then
                let answer = evaluateCall fact values (fun () -> Boolean(solver.FreshBoolean()))
                if not instantiating then instantiate fact values
                answer, alwaysTrue
            else
                let choice =
                    values
                    |> List.tryFindIndex (function
                        | Choice _ -> true
                        | _ -> false)
                match choice with
                | Some index ->
                    match values[index] with
                    | Choice(condition, whenTrue, whenFalse) ->
                        let side condition item =
                            under (solver.And pathCondition condition) (fun () ->
                                applyFact (List.updateAt index item values))
                        let yes, yesNeverFaults = side condition whenTrue
                        let no, noNeverFaults = side (solver.Not condition) whenFalse
                        chooseValue condition yes no,
                        solver.Or
                            (solver.And condition yesNeverFaults)
                            (solver.And (solver.Not condition) noNeverFaults)
                    | _ -> unknown "a choice was expected"
                | None ->
                    let head, headNeverFaults = evaluateGlobal fact []
                    let value, applicationNeverFaults = applyFunction head values
                    value, solver.And headNeverFaults applicationNeverFaults
        applyFact values

    and isWalk callee (arguments: Expr list) =
        context.Walks.ContainsKey callee
        && not (context.Contracts.ContainsKey callee)
        && (match context.Definitions[callee].Body.Form with
            | Form.Lambda(parameters, _) -> parameters.Length = arguments.Length
            | _ -> false)

    /// A walk takes one step wherever it is known what comes first. Where nothing is known of what is left, it gives
    /// any value of its type, and the same one for the same arguments.
    and evaluateWalk walk callee head kind (values: Value<'boolean, 'integer> list) =
        match restrictValue pathCondition values[walk.Argument] with
        | Choice(condition, whenTrue, whenFalse) ->
            let side condition item =
                under (solver.And pathCondition condition) (fun () ->
                    evaluateWalk walk callee head kind (List.updateAt walk.Argument item values))
            let yes, yesNeverFaults = side condition whenTrue
            let no, noNeverFaults = side (solver.Not condition) whenFalse
            chooseValue condition yes no, solver.BooleanChoice condition yesNeverFaults noNeverFaults
        // What a proof has already looked at is known here too.
        | Opaque id when openedLists.ContainsKey id ->
            evaluateWalk walk callee head kind (List.updateAt walk.Argument openedLists[id] values)
        | Opaque _ ->
            let value = evaluateCall callee values (fun () -> anyOpened kind)
            let neverFaults =
                if walk.IsTotal then
                    alwaysTrue
                else
                    let ends = { callee with Name = callee.Name + "$ends" }
                    evaluateCall ends values (fun () -> Boolean(solver.FreshBoolean())) |> expectBoolean
            value, neverFaults
        | _ ->
            let head, headNeverFaults = evaluate callee Map.empty head
            let value, applicationNeverFaults = applyFunction head values
            value, solver.And headNeverFaults applicationNeverFaults

    /// Assumes each proved lemma about the call that produced an opaque argument of this fact, with its fixed
    /// values read from the fact's arguments. A lemma that cannot be evaluated is left out.
    and instantiate fact (values: Value<'boolean, 'integer> list) =
        for position, value in List.indexed values do
            match value with
            | Opaque id when produced.ContainsKey id ->
                let callee, arguments = produced[id]
                let owner =
                    if callee.Name.EndsWith("$smaller", StringComparison.Ordinal) then
                        { callee with Name = callee.Name.Substring(0, callee.Name.Length - "$smaller".Length) }
                    else
                        callee
                for lemma in Map.tryFind owner context.Lemmas |> Option.defaultValue [] do
                    if lemma.Predicate = fact && lemma.ResultAt = position then
                        let fixedValues = lemma.FixedAt |> List.map (fun at -> values[at])
                        let inputs =
                            lemma.Order
                            |> List.map (function
                                | Choice1Of2 m -> fixedValues[m]
                                | Choice2Of2 i -> arguments[i])
                        instantiating <- true
                        try
                            try
                                under alwaysTrue (fun () ->
                                    let body, _ = evaluate lemma.Name Map.empty lemma.Body
                                    let holds, _ = applyFunction body (inputs @ [ value ])
                                    solver.Assume(expectBoolean holds))
                            with Unknown _ ->
                                ()
                        finally
                            instantiating <- false
            | _ -> ()

    and evaluateContract callee result values =
        if contractsBeingOpened.Contains callee then unknown "a contract predicate depends cyclically on its function"
        contractsBeingOpened <- contractsBeingOpened.Add callee
        try
            let value = evaluateCall callee values (fun () -> arbitraryValue Set.empty result)
            match value with
            | Opaque id -> produced[id] <- (callee, values)
            | _ -> ()
            let mutable neverFaults, requiresHold, ensuresHold = alwaysTrue, alwaysTrue, alwaysTrue
            for requires, ensures in context.Contracts[callee] do
                let inputs = List.take (fst (Arrows.split requires.Type)).Length values
                let predicate, predicateNeverFaults = evaluate callee Map.empty requires
                let condition, applicationNeverFaults = applyFunction predicate inputs
                let condition = expectBoolean condition
                neverFaults <-
                    solver.And
                        neverFaults
                        (solver.And predicateNeverFaults (solver.And applicationNeverFaults condition))
                requiresHold <- solver.And requiresHold condition
                let promise, promiseNeverFaults = evaluate callee Map.empty ensures
                let promise, applicationNeverFaults = applyFunction promise (inputs @ [ value ])
                ensuresHold <-
                    solver.And
                        ensuresHold
                        (solver.And promiseNeverFaults (solver.And applicationNeverFaults (expectBoolean promise)))
            solver.Assume(solver.Or (solver.Not(solver.And pathCondition requiresHold)) ensuresHold)
            value, neverFaults
        finally
            contractsBeingOpened <- contractsBeingOpened.Remove callee

    and evaluateGlobal callee instantiation =
        match globalValues.TryGetValue((callee, instantiation)) with
        | true, value -> value
        | _ ->
            // A top-level value is input-independent: cache it only under the unconditional path.
            let value = under alwaysTrue (fun () -> evaluate callee Map.empty context.Definitions[callee].Body)
            globalValues[(callee, instantiation)] <- value
            value

    and evaluateConditional evaluate condition whenTrue whenFalse =
        let condition, conditionNeverFaults = evaluate condition
        let condition = expectBoolean condition
        match solver.Certainly pathCondition condition with
        | Some true ->
            let value, branchNeverFaults = under (solver.And pathCondition condition) (fun () -> evaluate whenTrue)
            value, solver.And conditionNeverFaults branchNeverFaults
        | Some false ->
            let value, branchNeverFaults =
                under (solver.And pathCondition (solver.Not condition)) (fun () -> evaluate whenFalse)
            value, solver.And conditionNeverFaults branchNeverFaults
        | None ->
            let whenTrue, trueNeverFaults = under (solver.And pathCondition condition) (fun () -> evaluate whenTrue)
            let whenFalse, falseNeverFaults =
                under (solver.And pathCondition (solver.Not condition)) (fun () -> evaluate whenFalse)
            chooseValue condition whenTrue whenFalse,
            solver.And conditionNeverFaults (solver.BooleanChoice condition trueNeverFaults falseNeverFaults)

    and evaluateUpdate evaluate target fields =
        let target, targetNeverFaults = evaluate target
        let values, fieldsNeverFault = evaluateAll evaluate (List.map snd fields)
        let replace =
            function
            | Record previous ->
                Record(
                    List.fold2 (fun previous (label, _) value -> Map.add label value previous) previous fields values
                )
            | _ -> unknown "record replacement is not modelled"
        mapChoices replace target, solver.And targetNeverFaults fieldsNeverFault

    and evaluateBindings name environment group body =
        let mutable scope, bindingsNeverFault = environment, alwaysTrue
        if group.Recursive then
            let recursiveScope = ref environment
            for binding in group.Bindings do
                match binding.Body.Form with
                | Form.Lambda(parameters, body) ->
                    let value =
                        Function(
                            parameters.Length,
                            fun values -> evaluate name (bindArguments recursiveScope.Value parameters values) body
                        )
                    recursiveScope.Value <- recursiveScope.Value.Add(binding.Local, value)
                | _ -> unknown "recursive local binding is not a function"
            scope <- recursiveScope.Value
        else
            for binding in group.Bindings do
                let value, neverFaults = evaluate name scope binding.Body
                scope <- scope.Add(binding.Local, value)
                bindingsNeverFault <- solver.And bindingsNeverFault neverFaults
        let value, bodyNeverFaults = evaluate name scope body
        value, solver.And bindingsNeverFault bodyNeverFaults

    and evaluateMatch name environment kind subject tree (branches: Branch list) =
        let subject, subjectNeverFaults = evaluate name environment subject
        let rec decide condition =
            function
            | Tree.Leaf(index, places) ->
                let branch = branches[index]
                under condition (fun () ->
                    evaluate
                        name
                        (bindArguments
                            environment
                            branch.Parameters
                            (List.map (readPlace (restrictValue condition subject)) places))
                        branch.Body)
            | Tree.Switch(at, cases, otherwise) ->
                let rec alternatives condition =
                    function
                    | [] ->
                        match otherwise with
                        | Some tree -> decide condition tree
                        | None when not context.IsStep -> unknown "an exhaustive match had no reachable case"
                        | None ->
                            // Every value has a case, so nothing gets here.
                            under condition (fun () ->
                                notePathAsImpossible ()
                                impossiblePart kind),
                            alwaysTrue
                    | (test, tree) :: remaining ->
                        let conditionHolds =
                            under condition (fun () ->
                                patternMatches test (readPlace (restrictValue condition subject) at))
                        match solver.Certainly condition conditionHolds with
                        | Some true -> decide (solver.And condition conditionHolds) tree
                        | Some false -> alternatives condition remaining
                        | None when remaining.IsEmpty && otherwise.IsNone ->
                            decide (solver.And condition conditionHolds) tree
                        | None ->
                            let whenTrue, trueNeverFaults = decide (solver.And condition conditionHolds) tree
                            let whenFalse, falseNeverFaults =
                                alternatives (solver.And condition (solver.Not conditionHolds)) remaining
                            chooseValue conditionHolds whenTrue whenFalse,
                            solver.BooleanChoice conditionHolds trueNeverFaults falseNeverFaults
                alternatives condition cases
        let value, matchNeverFaults = decide pathCondition tree
        value, solver.And subjectNeverFaults matchNeverFaults

    and assumeRules kind value =
        match restrictValue pathCondition value with
        | Choice(condition, whenTrue, whenFalse) ->
            under (solver.And pathCondition condition) (fun () -> assumeRules kind whenTrue)
            under (solver.And pathCondition (solver.Not condition)) (fun () -> assumeRules kind whenFalse)
        | value ->
            for rule in Map.tryFind kind context.InputRules |> Option.defaultValue [] do
                let predicate, predicateNeverFaults = evaluate root.Name Map.empty rule
                let result, applicationNeverFaults = applyFunction predicate [ value ]
                solver.Assume(
                    solver.Or
                        (solver.Not pathCondition)
                        (solver.And predicateNeverFaults (solver.And applicationNeverFaults (expectBoolean result)))
                )
            match kind, value with
            | Type.Tuple kinds, Product values -> List.iter2 assumeRules kinds values
            | Type.Record(kinds, _), Record values ->
                kinds |> Map.iter (fun label kind -> assumeRules kind values[label])
            | Type.Named(name, instantiation), Case(constructor, values) ->
                match Map.tryFind name context.Types with
                | Some definition ->
                    let kinds =
                        definition.Cases
                        |> List.find (fst >> (=) constructor)
                        |> snd
                        |> List.map (Types.instantiate definition.Parameters instantiation)
                    List.iter2 assumeRules kinds values
                | None -> ()
            | _ -> ()
    let mutable functionInputs = 0
    let rec fromInput (shape: ChecksInput.Shape) =
        match shape.Form with
        | ChecksInput.Whole slot -> Number(solver.InputInteger slot)
        | ChecksInput.Bit slot -> Boolean(solver.InputBoolean slot)
        | ChecksInput.Text slot ->
            match shape.Type with
            | Type.Named(name, [ item ]) when Language.primitive name = Some Primitive.List ->
                listsOf[-slot - 1] <- item
            | _ -> ()
            Opaque(-slot - 1)
        | ChecksInput.Unit -> Unit
        | ChecksInput.Tuple items -> Product(List.map fromInput items)
        | ChecksInput.Record fields ->
            Record(fields |> List.map (fun (label, shape) -> label, fromInput shape) |> Map.ofList)
        | ChecksInput.Case(constructor, _, items) -> Case(constructor, List.map fromInput items)
        | ChecksInput.Nil -> List []
        | ChecksInput.Cons(head, tail) ->
            mapChoices
                (function
                | List rest -> List(fromInput head :: rest)
                | tail -> Cons(fromInput head, tail))
                (fromInput tail)
        | ChecksInput.Select(slot, whenFalse, whenTrue) ->
            chooseValue (solver.InputBoolean slot) (fromInput whenTrue) (fromInput whenFalse)
        | ChecksInput.Pick _
        | ChecksInput.Call _ -> unknown "recursive inputs are sampled, not proved by induction"
        | ChecksInput.Function(keys, result, _) ->
            functionInputs <- functionInputs + 1
            let identity = { root.Name with Name = $"$inputFunction/{functionInputs}" }
            Function(
                keys.Length,
                fun arguments ->
                    let value = evaluateCall identity arguments (fun () -> arbitraryValue Set.empty result.Type)
                    assumeRules result.Type value
                    value, alwaysTrue
            )
    member _.Question(plan: ChecksInput.Plan) =
        try
            let bits = plan.Bits |> Array.sumBy (fun isBit -> if isBit then 1 else integerWidth)
            if bits - integerWidth * (ChecksInput.texts plan).Count > maximumInputBits then
                unknown $"symbolic inputs exceed {maximumInputBits} bits"
            let values = List.map fromInput plan.Arguments
            let head, headNeverFaults = evaluate root.Name Map.empty root.Body
            let value, applicationNeverFaults = applyFunction head values
            {
                Violation =
                    solver.Or
                        takenAsImpossible
                        (solver.Not(
                            solver.And headNeverFaults (solver.And applicationNeverFaults (expectBoolean value))
                        ))
                HasFunctionInputs = functionInputs > 0
            }
        with
        | Unknown _ -> reraise ()
        | Limitation reason -> incomplete reason
        | error ->
            match solver.LimitReason error with
            | Some reason -> incomplete reason
            | None -> incomplete (Reason.ProverBug("symbolic translation failed: " + error.Message))

let question solver context root plan = Translation(solver, context, root).Question plan
