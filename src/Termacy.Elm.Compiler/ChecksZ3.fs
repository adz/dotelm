/// Bit-vector scalar algebra and process isolation for the shared checked-core translation.
module internal Termacy.Elm.Compiler.ChecksZ3

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

open Termacy.Elm.Compiler.ChecksOutcome

/// Finds the z3 program like every bundled program: TERMACY_Z3 overrides, then the repository
/// copy, then the copy a publish places beside the tool, then PATH.
let findZ3 () = Bundled.find "TERMACY_Z3" "z3" "z3"

/// The one notice a prove run shows when z3 was not found beside the tool.
let missingNotice () =
    if findZ3 () = "z3" then
        Some
            "z3 was not found beside the tool; run scripts/restore-z3.sh or set TERMACY_Z3 to its path before a full check."
    else
        None

type Z3 = { Path: string; Timeout: int }

// Bound both the generated script and the isolated solver's memory, independently of its deadline.
let private maximumTermCharacters = 1048576
let private maximumTerms = 20000
let private solverMemoryMegabytes = 256
let private termBudgetReason = Reason.TermBudget(maximumTermCharacters, maximumTerms)

let private stopTimedOut (child: Process) finishSending =
    // Exit can race the kill. A failed kill is harmless only after the child has exited.
    try
        child.Kill(true)
    with
    | :? InvalidOperationException when child.HasExited -> ()
    | :? System.ComponentModel.Win32Exception when child.HasExited -> ()
    child.WaitForExit()
    // Reaping a timed-out child closes its pipe; that failed write is already a timeout.
    try
        finishSending ()
    with
    | :? IOException -> ()
    | :? ObjectDisposedException -> ()

let private runZ3 (configuration: Z3) (script: string) : Result<string, Reason> =
    try
        let start = ProcessStartInfo(configuration.Path)
        start.ArgumentList.Add "-in"
        start.ArgumentList.Add $"-memory:{solverMemoryMegabytes}"
        start.RedirectStandardInput <- true
        start.RedirectStandardOutput <- true
        start.RedirectStandardError <- true
        start.UseShellExecute <- false
        use child = new Process()
        child.StartInfo <- start
        if not (child.Start()) then
            Error(Reason.SolverFailure "z3 did not start")
        else
            let outputTask = child.StandardOutput.ReadToEndAsync()
            let errorTask = child.StandardError.ReadToEndAsync()
            let sending = task {
                do! child.StandardInput.WriteAsync script
                child.StandardInput.Close()
            }
            // The deadline includes pipe writes; a full pipe must not strand the host or its child.
            if not (child.WaitForExit configuration.Timeout) then
                stopTimedOut child (fun () -> sending.GetAwaiter().GetResult())
                Error Reason.SolverTimeout
            else
                sending.GetAwaiter().GetResult()
                let output = outputTask.GetAwaiter().GetResult()
                let errors = errorTask.GetAwaiter().GetResult()
                if child.ExitCode <> 0 then Error(Reason.SolverFailure("z3 failed: " + errors.Trim())) else Ok output
    with
    | :? System.ComponentModel.Win32Exception ->
        Error(
            Reason.SolverFailure
                $"z3 was not found at {configuration.Path}; run scripts/restore-z3.sh or set TERMACY_Z3 to its path"
        )
    | :? IOException as error -> Error(Reason.SolverFailure("z3 could not run: " + error.Message))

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
    Assumptions: ResizeArray<Term>
    Shared: Dictionary<Sort * string, Term>
    Negations: Dictionary<Term, Term>
    Conjuncts: Dictionary<Term, Set<Term>>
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

let private checkedArithmetic terms operation overflow left right =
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

let private multiply terms left right =
    match left, right with
    | Whole 0L, _
    | _, Whole 0L -> Whole 0L, True
    | Whole 1L, other
    | other, Whole 1L -> other, True
    | _ -> checkedArithmetic terms "bvmul" "bvsmulo" left right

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
        choose terms Integer byZero (Whole 0L) quotient, negate terms faults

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

let private scriptPrefix terms (configuration: Z3) (plan: ChecksInput.Plan) violation =
    let declarations = [
        for slot in 0 .. plan.Bits.Length - 1 ->
            let sort = if plan.Bits[slot] then Boolean else Integer
            $"(declare-const v{slot} {sortText sort})"
    ]
    let unknownDeclarations = [
        for slot in 1 .. terms.Unknowns do
            yield $"(declare-const p{slot} {sortText Integer})"
            yield $"(declare-const q{slot} {sortText Boolean})"
    ]
    String.concat
        "\n"
        ([ "(set-option :timeout " + string configuration.Timeout + ")"; "(set-logic QF_BV)" ]
         @ declarations
         @ unknownDeclarations
         @ List.ofSeq terms.Bindings
         @ [ $"(assert {termText violation})" ])

type private Status =
    | Satisfiable
    | Unsatisfiable
    | Undecided
let private status (reply: string) =
    let matches word = Regex.Match(reply, $@"^\s*{word}\s*$", RegexOptions.Multiline).Success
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

let private query configuration prefix (root: Definition) (plan: ChecksInput.Plan) hasFunctionInputs =
    let incomplete reason = Incomplete(root.Name, root.Body.Site, reason)
    match runZ3 configuration (prefix + "\n(check-sat)\n") with
    | Error reason -> incomplete reason
    | Ok reply ->
        match status reply with
        | Unsatisfiable -> Valid
        | Undecided -> incomplete Reason.SolverUndecided
        | Satisfiable when hasFunctionInputs -> incomplete Reason.FunctionModelUnconfirmed
        | Satisfiable when plan.Bits.Length = 0 -> Counterexample [||]
        | Satisfiable ->
            let requested = [ for slot in 0 .. plan.Bits.Length - 1 -> $"v{slot}" ] |> String.concat " "
            match runZ3 configuration (prefix + $"\n(check-sat)\n(get-value ({requested}))\n") with
            | Error reason -> incomplete reason
            | Ok reply -> Counterexample(modelInputs plan reply)

let solve context configuration (root: Definition) plan =
    let terms = {
        Bindings = ResizeArray()
        Assumptions = ResizeArray()
        Shared = Dictionary()
        Negations = Dictionary()
        Conjuncts = Dictionary()
        Characters = 0
        Unknowns = 0
    }
    try
        let question = ChecksTranslate.question (scalarAlgebra terms) context root plan
        let violation = conjoin terms question.Violation (terms.Assumptions |> Seq.fold (conjoin terms) True)
        match violation with
        | False -> Valid
        | _ ->
            query configuration (scriptPrefix terms configuration plan violation) root plan question.HasFunctionInputs
    with
    | ChecksTranslate.Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | ChecksTranslate.Limitation reason -> Incomplete(root.Name, root.Body.Site, reason)
    | error -> Incomplete(root.Name, root.Body.Site, Reason.ProverBug("z3 query failed: " + error.Message))
