/// Bit-vector scalar algebra and process isolation for the shared checked-core translation.
module internal DotElm.Compiler.ChecksZ3

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Text
open System.Text.RegularExpressions
open Axial
open DotElm.Programs
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

open DotElm.Compiler.ChecksOutcome

/// Finds the z3 program like every bundled program: the override, then the repository
/// copy, then the copy a publish places beside the tool, then PATH.
let findZ3 (overridePath: string option) = Bundled.find overridePath "z3" "z3"

/// The one notice a prove run shows when z3 was not found beside the tool.
let missingNotice (path: string) =
    if path = "z3" then
        Some
            "z3 was not found beside the tool; run scripts/restore-z3.sh or set DOTELM_Z3 to its path before a full check."
    else
        None

/// `Timeout` is a budget in milliseconds of this machine when it is not busy. z3 is given it as work, so that the
/// same question gets the same answer however busy the machine is; time only stops a z3 that hangs. `Patience` is how
/// many times its budget that takes.
type Z3 = { Path: string; Timeout: int; Patience: float }

/// The budget of a question that must be settled if it can be. A smaller one is for an answer that has to be quick.
let fullMilliseconds = 2000

/// About what z3 does in a millisecond here (`:rlimit-count`): 3.7 million in a second was measured.
let private workPerMillisecond = 4000L

/// When to stop a z3 that hangs, in milliseconds.
let private patient (configuration: Z3) = int (float configuration.Timeout * configuration.Patience)

let settings (configuration: Z3) = [
    $"(set-option :rlimit {int64 configuration.Timeout * workPerMillisecond})"
    $"(set-option :timeout {patient configuration})"
]

// Bound both the generated script and the isolated solver's memory, independently of its deadline.
let private maximumTermCharacters = 1048576
let private maximumTerms = 20000
let private solverMemoryMegabytes = 256
let private termBudgetReason = Reason.TermBudget(maximumTermCharacters, maximumTerms)

/// The first program this process runs takes some 200 ms longer than the rest, while .NET prepares the code for it.
/// A quick proof has less time than that, so a question without content goes first, beside other work.
let private firstRun (path: string) =
    lazy
        (let over: Deferred<Never, unit> =
            Deferred.make () |> Flow.run () |> Exit.toResult |> Result.defaultWith Never.absurd
         Flow.attemptBlocking (fun _ -> Tools.runWithin 5000 path [ "-in" ] "(check-sat)\n")
         |> Flow.onExit (fun _ -> Deferred.succeed () over |> Flow.ignore)
         |> App.start ()
         |> ignore
         over)

let private firstRuns = ConcurrentDictionary<string, Lazy<Deferred<Never, unit>>>()

/// Starts the first question in the background, once for each solver, and gives the run that ready waits for.
let prepare (path: string) =
    let run = firstRuns.GetOrAdd(path, firstRun)
    run.Force() |> ignore
    run

/// Waits until a question takes only its own time.
let ready (run: Lazy<Deferred<Never, unit>>) = Deferred.await run.Value |> Flow.run () |> ignore

let private runZ3 (configuration: Z3) (script: string) : Result<string, Reason> =
    match
        Tools.runWithin
            (patient configuration + 100)
            configuration.Path
            [ "-in"; $"-memory:{solverMemoryMegabytes}" ]
            script
    with
    | None -> Error Reason.SolverTimeout
    | Some(Ok reply) -> Ok(Encoding.UTF8.GetString reply)
    | Some(Error(Tools.Problem.Refused errors)) -> Error(Reason.SolverFailure("z3 failed: " + errors))
    | Some(Error(Tools.Problem.Interrupted reason)) -> Error(Reason.SolverFailure("z3 could not run: " + reason))
    | Some(Error(Tools.Problem.NotStarted _)) ->
        Error(
            Reason.SolverFailure
                $"z3 was not found at {configuration.Path}; run scripts/restore-z3.sh or set DOTELM_Z3 to its path"
        )

type private Sort =
    | Boolean
    | Integer
let private sortText =
    function
    | Boolean -> "Bool"
    | Integer -> "(_ BitVec 64)"

type private Term =
    | True
    | False
    | Whole of int64
    | Named of string

let private termText =
    function
    | True -> "true"
    | False -> "false"
    | Whole value -> $"(_ bv{uint64 value} 64)"
    | Named name -> name

type private Terms = {
    Bindings: ResizeArray<string>
    /// What each binding is, by itself.
    Steps: ResizeArray<struct (Sort * string)>
    Assumptions: ResizeArray<Term>
    Shared: Dictionary<Sort * string, Term>
    Negations: Dictionary<Term, Term>
    Conjuncts: Dictionary<Term, Set<Term>>
    /// Multiplications and divisions that are slow to work out exactly, by the name of their result.
    Slow: Dictionary<string, ChecksFacts.Use>
    mutable Characters: int
    mutable Unknowns: int
}

let private share terms sort (text: string) =
    match terms.Shared.TryGetValue((sort, text)) with
    | true, name -> name
    | _ ->
        terms.Characters <- terms.Characters + text.Length
        if terms.Characters > maximumTermCharacters || terms.Bindings.Count >= maximumTerms then
            raise (ChecksTranslate.Limitation termBudgetReason)
        let name = $"s{terms.Bindings.Count}"
        terms.Bindings.Add $"(define-fun {name} () {sortText sort} {text})"
        terms.Steps.Add(struct (sort, text))
        let term = Named name
        terms.Shared[(sort, text)] <- term
        term

let private negate terms =
    function
    | True -> False
    | False -> True
    | value ->
        match terms.Negations.TryGetValue value with
        | true, previous -> previous
        | _ ->
            let result = share terms Boolean $"(not {termText value})"
            terms.Negations[result] <- value
            terms.Negations[value] <- result
            result

let private conjoin terms left right =
    match left, right with
    | False, _
    | _, False -> False
    | True, other -> other
    | other, True -> other
    | _ when left = right -> left
    | _ ->
        let parts value =
            match terms.Conjuncts.TryGetValue value with
            | true, found -> found
            | _ -> Set.singleton value
        let items = Set.union (parts left) (parts right)
        let hasContradiction =
            items
            |> Set.exists (fun item ->
                match terms.Negations.TryGetValue item with
                | true, inverse -> items.Contains inverse
                | _ -> false)
        if hasContradiction then
            False
        else
            let result = share terms Boolean $"(and {termText left} {termText right})"
            terms.Conjuncts[result] <- items
            result

let private disjoin terms left right =
    match left, right with
    | True, _
    | _, True -> True
    | False, other -> other
    | other, False -> other
    | _ when left = right -> left
    | _ -> share terms Boolean $"(or {termText left} {termText right})"

let private exclusiveOr terms left right =
    match left, right with
    | _ when left = right -> False
    | True, other
    | other, True -> negate terms other
    | False, other
    | other, False -> other
    | _ -> share terms Boolean $"(xor {termText left} {termText right})"

let private choose terms sort condition whenTrue whenFalse =
    match sort, condition, whenTrue, whenFalse with
    | _ when whenTrue = whenFalse -> whenTrue
    | _, True, _, _ -> whenTrue
    | _, False, _, _ -> whenFalse
    | Boolean, _, True, False -> condition
    | Boolean, _, False, True -> negate terms condition
    | _ -> share terms sort $"(ite {termText condition} {termText whenTrue} {termText whenFalse})"

let private checkedArithmetic terms (operation: string) (overflow: string) left right =
    share terms Integer $"({operation} {termText left} {termText right})",
    negate terms (share terms Boolean $"({overflow} {termText left} {termText right})")

let private add terms left right =
    match left, right with
    | Whole 0L, other
    | other, Whole 0L -> other, True
    | _ -> checkedArithmetic terms "bvadd" "bvsaddo" left right

let private subtract terms left right =
    match left, right with
    | _ when left = right -> Whole 0L, True
    | other, Whole 0L -> other, True
    | _ -> checkedArithmetic terms "bvsub" "bvssubo" left right

let private slow terms kind left right result =
    let use': ChecksFacts.Use = { Name = termText result; Kind = kind; Left = termText left; Right = termText right }
    terms.Slow[use'.Name] <- use'

let private multiply terms left right =
    match left, right with
    | Whole 0L, _
    | _, Whole 0L -> Whole 0L, True
    | Whole 1L, other
    | other, Whole 1L -> other, True
    | _ ->
        let result = share terms Integer $"(bvmul {termText left} {termText right})"
        let tooLarge = share terms Boolean $"(bvsmulo {termText left} {termText right})"
        slow terms (ChecksFacts.Kind.Product(termText tooLarge)) left right result
        result, negate terms tooLarge

/// Elm's `//` as Numbers.DivideWhole runs it. bvsdiv truncates toward zero like .NET; only division by 0 and the
/// smallest Int divided by -1 differ from it.
let private divide terms left right =
    let equal left right = if left = right then True else share terms Boolean $"(= {termText left} {termText right})"
    match left, right with
    | _, Whole 0L -> Whole 0L, True
    | other, Whole 1L -> other, True
    | Whole number, Whole divisor when divisor <> -1L -> Whole(number / divisor), True
    | _ ->
        let quotient = share terms Integer $"(bvsdiv {termText left} {termText right})"
        let byZero = equal right (Whole 0L)
        let faults = conjoin terms (equal left (Whole Int64.MinValue)) (equal right (Whole -1L))
        let answer = choose terms Integer byZero (Whole 0L) quotient
        slow terms (ChecksFacts.Kind.Quotient(termText answer)) left right quotient
        answer, negate terms faults

/// `remainderBy` and `modBy` as Numbers runs them: bvsrem has the number's sign and bvsmod the divisor's, also by -1.
let private remainder terms kind (operation: string) divisor number =
    match divisor with
    | Whole 0L -> Whole 0L, False
    | Whole 1L -> Whole 0L, True
    | _ ->
        let isZero =
            match divisor with
            | Whole _ -> False
            | _ -> share terms Boolean $"(= {termText divisor} {termText (Whole 0L)})"
        let result = share terms Integer $"({operation} {termText number} {termText divisor})"
        slow terms kind number divisor result
        result, negate terms isZero

let private freshUnknown terms prefix () =
    terms.Unknowns <- terms.Unknowns + 1
    Named(prefix + string terms.Unknowns)

let private certainly terms path condition =
    match conjoin terms path condition with
    | False -> Some false
    | _ ->
        match conjoin terms path (negate terms condition) with
        | False -> Some true
        | _ -> None

let private scalarAlgebra terms : ChecksTranslate.Algebra<Term, Term> = {
    True = True
    False = False
    Integer = Whole
    And = conjoin terms
    Or = disjoin terms
    Not = negate terms
    Xor = exclusiveOr terms
    BooleanChoice = choose terms Boolean
    IntegerChoice = choose terms Integer
    Add = add terms
    Subtract = subtract terms
    Multiply = multiply terms
    Divide = divide terms
    Remainder = remainder terms ChecksFacts.Kind.Remainder "bvsrem"
    Modulo = remainder terms ChecksFacts.Kind.Modulo "bvsmod"
    EqualInteger =
        fun left right ->
            match left, right with
            | _ when left = right -> True
            | _ -> share terms Boolean $"(= {termText left} {termText right})"
    Less =
        fun left right ->
            match left, right with
            | _ when left = right -> False
            | _ -> share terms Boolean $"(bvslt {termText left} {termText right})"
    FreshBoolean = freshUnknown terms "q"
    FreshInteger = freshUnknown terms "p"
    InputBoolean = fun slot -> Named $"v{slot}"
    InputInteger = fun slot -> Named $"v{slot}"
    Certainly = certainly terms
    Assume = terms.Assumptions.Add
    Check = ignore
    LimitReason = fun _ -> None
}

let private facts = ChecksFacts.Facts 64

let private declared (plan: ChecksInput.Plan) terms = [
    for slot in 0 .. plan.Bits.Length - 1 do
        $"v{slot}", (if plan.Bits[slot] then Boolean else Integer)
    for slot in 1 .. terms.Unknowns do
        $"p{slot}", Integer
        $"q{slot}", Boolean
]

/// The question of whole numbers, with any number for which the facts hold in place of each slow result.
let private withFacts terms (configuration: Z3) plan violation =
    let declare (name, sort) = [
        match sort with
        | Boolean -> $"(declare-const {name} Bool)"
        | Integer ->
            $"(declare-const {name} Int)"
            $"(assert {facts.InRange name})"
    ]
    let steps = [
        for index in 0 .. terms.Bindings.Count - 1 do
            let name = $"s{index}"
            let struct (sort, step) = terms.Steps[index]
            match facts.Whole step with
            | Some whole ->
                let sort = if sort = Boolean then "Bool" else "Int"
                $"(define-fun {name} () {sort} {whole})"
            | None -> yield! declare (name, sort)
    ]
    let uses = List.ofSeq terms.Slow.Values
    let said = List.collect facts.Of uses @ ChecksFacts.between facts uses
    String.concat
        "\n"
        (settings configuration
         @ [ "(set-logic QF_LIA)" ]
         @ List.collect declare (declared plan terms)
         @ steps
         @ [ for fact in said -> $"(assert {fact})" ]
         @ [ $"(assert {termText violation})"; "(check-sat)"; "" ])

let private scriptPrefix terms (configuration: Z3) (plan: ChecksInput.Plan) violation =
    String.concat
        "\n"
        (settings configuration
         @ [ "(set-logic QF_BV)" ]
         @ [ for name, sort in declared plan terms -> $"(declare-const {name} {sortText sort})" ]
         @ List.ofSeq terms.Bindings
         @ [ $"(assert {termText violation})" ])

type private Status =
    | Satisfiable
    | Unsatisfiable
    | Undecided
let private status (reply: string) =
    let matches (word: string) = Regex.Match(reply, $@"^\s*{word}\s*$", RegexOptions.Multiline).Success
    match reply with
    | _ when matches "unsat" -> Unsatisfiable
    | _ when matches "sat" -> Satisfiable
    | _ -> Undecided

let private modelInputs (plan: ChecksInput.Plan) reply =
    plan.Bits
    |> Array.mapi (fun slot isBit ->
        let found = Regex.Match(reply, $@"\((v{slot})\s+(#x[0-9a-fA-F]+|true|false)\)")
        if not found.Success then
            raise (ChecksTranslate.Limitation(Reason.Unsupported "z3 returned no value for an input"))
        let value = found.Groups[2].Value
        match isBit, value with
        | true, "true" -> 1L
        | true, _ -> 0L
        | false, _ -> int64 (Convert.ToUInt64(value.Substring 2, 16)))

/// On our questions z3's general solver takes less than half the time of what `(check-sat)` chooses for bit vectors.
let private quickly = "(check-sat-using smt)"

/// Asks the fast way first. What that can't decide is asked the usual way, unless the answer has to be quick.
let private ask (configuration: Z3) script =
    let undecided =
        function
        | Error Reason.SolverTimeout -> true
        | Error _ -> false
        | Ok reply -> status reply = Undecided
    let first = runZ3 configuration (script quickly)
    if undecided first && configuration.Timeout >= fullMilliseconds then
        runZ3 configuration (script "(check-sat)")
    else
        first

let private query configuration prefix (root: Definition) (plan: ChecksInput.Plan) hasFunctionInputs =
    let incomplete reason = Incomplete(root.Name, root.Body.Site, reason)
    match ask configuration (fun check -> prefix + "\n" + check + "\n") with
    | Error reason -> incomplete reason
    | Ok reply ->
        match status reply with
        | Unsatisfiable -> Valid
        | Undecided -> incomplete Reason.SolverUndecided
        | Satisfiable when hasFunctionInputs -> incomplete Reason.FunctionModelUnconfirmed
        | Satisfiable when plan.Bits.Length = 0 -> Counterexample [||]
        | Satisfiable ->
            let requested = [ for slot in 0 .. plan.Bits.Length - 1 -> $"v{slot}" ] |> String.concat " "
            match ask configuration (fun check -> prefix + $"\n{check}\n(get-value ({requested}))\n") with
            | Error reason -> incomplete reason
            | Ok reply -> Counterexample(modelInputs plan reply)

let solve context configuration (root: Definition) plan =
    let terms = {
        Bindings = ResizeArray()
        Steps = ResizeArray()
        Assumptions = ResizeArray()
        Shared = Dictionary()
        Negations = Dictionary()
        Conjuncts = Dictionary()
        Slow = Dictionary()
        Characters = 0
        Unknowns = 0
    }
    try
        let question = ChecksTranslate.question (scalarAlgebra terms) context root plan
        let violation = conjoin terms question.Violation (terms.Assumptions |> Seq.fold (conjoin terms) True)
        match violation with
        | False -> Valid
        | _ ->
            let isProvedByFacts () =
                match runZ3 configuration (withFacts terms configuration plan violation) with
                | Ok reply -> status reply = Unsatisfiable
                | Error _ -> false
            if terms.Slow.Count > 0 && isProvedByFacts () then
                Valid
            else
                query
                    configuration
                    (scriptPrefix terms configuration plan violation)
                    root
                    plan
                    question.HasFunctionInputs
    with
    | ChecksTranslate.Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | ChecksTranslate.Limitation reason -> Incomplete(root.Name, root.Body.Site, reason)
    | error -> Incomplete(root.Name, root.Body.Site, Reason.ProverBug("z3 query failed: " + error.Message))
