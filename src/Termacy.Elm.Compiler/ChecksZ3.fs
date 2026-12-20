/// Bit-vector scalar algebra and process isolation for the shared checked-core translation.
module internal Termacy.Elm.Compiler.ChecksZ3

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

type Outcome =
    | Valid
    | Counterexample of int64 array
    | Incomplete of GlobalName * Site * string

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
let private termBudgetReason = "SMT term-size bound exhausted (1 MiB / 20000 terms); simplify the property"

let private runZ3 (configuration: Z3) (script: string) : Result<string, string> =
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
            Error "z3 did not start"
        else
            let outputTask = child.StandardOutput.ReadToEndAsync()
            let errorTask = child.StandardError.ReadToEndAsync()
            let sending = task {
                do! child.StandardInput.WriteAsync script
                child.StandardInput.Close()
            }
            // The deadline includes pipe writes; a full pipe must not strand the host or its child.
            if not (child.WaitForExit configuration.Timeout) then
                try
                    child.Kill(true)
                with _ ->
                    ()
                child.WaitForExit()
                try
                    sending.GetAwaiter().GetResult()
                with _ ->
                    ()
                Error "z3 exceeded its per-property time limit"
            else
                sending.GetAwaiter().GetResult()
                let output = outputTask.GetAwaiter().GetResult()
                let errors = errorTask.GetAwaiter().GetResult()
                if child.ExitCode <> 0 then Error("z3 failed: " + errors.Trim()) else Ok output
    with
    | :? System.ComponentModel.Win32Exception ->
        Error $"z3 was not found at {configuration.Path}; run scripts/restore-z3.sh or set TERMACY_Z3 to its path"
    | :? IOException as error -> Error("z3 could not run: " + error.Message)

type private Sort =
    | Boolean
    | Integer
let private sortText =
    function
    | Boolean -> "Bool"
    | Integer -> "(_ BitVec 64)"
let private alwaysTrue, alwaysFalse = "true", "false"
let private integerConstant (value: int64) = $"(_ bv{uint64 value} 64)"
let private zero, one = integerConstant 0L, integerConstant 1L

type private Terms =
    { Bindings: ResizeArray<string>
      Assumptions: ResizeArray<string>
      Shared: Dictionary<Sort * string, string>
      Negations: Dictionary<string, string>
      Conjuncts: Dictionary<string, Set<string>>
      mutable Characters: int
      mutable Unknowns: int }

let private share terms sort (text: string) =
    if not (text.StartsWith "(") then
        text
    else
        match terms.Shared.TryGetValue((sort, text)) with
        | true, name -> name
        | _ ->
            terms.Characters <- terms.Characters + text.Length
            if terms.Characters > maximumTermCharacters || terms.Bindings.Count >= maximumTerms then
                raise (ChecksTranslate.Limitation termBudgetReason)
            let name = $"s{terms.Bindings.Count}"
            terms.Bindings.Add $"(define-fun {name} () {sortText sort} {text})"
            terms.Shared[(sort, text)] <- name
            name

let private negate terms value =
    if value = alwaysTrue then
        alwaysFalse
    elif value = alwaysFalse then
        alwaysTrue
    else
        match terms.Negations.TryGetValue value with
        | true, previous -> previous
        | _ ->
            let result = share terms Boolean $"(not {value})"
            terms.Negations[result] <- value
            terms.Negations[value] <- result
            result

let private conjoin terms left right =
    if left = alwaysFalse || right = alwaysFalse then
        alwaysFalse
    elif left = alwaysTrue then
        right
    elif right = alwaysTrue || left = right then
        left
    else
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
            alwaysFalse
        else
            let result = share terms Boolean $"(and {left} {right})"
            terms.Conjuncts[result] <- items
            result

let private disjoin terms left right =
    if left = alwaysTrue || right = alwaysTrue then alwaysTrue
    elif left = alwaysFalse then right
    elif right = alwaysFalse || left = right then left
    else share terms Boolean $"(or {left} {right})"

let private exclusiveOr terms left right =
    if left = right then alwaysFalse
    elif left = alwaysTrue then negate terms right
    elif right = alwaysTrue then negate terms left
    elif left = alwaysFalse then right
    elif right = alwaysFalse then left
    else share terms Boolean $"(xor {left} {right})"

let private choose terms sort condition whenTrue whenFalse =
    if whenTrue = whenFalse then whenTrue
    elif condition = alwaysTrue then whenTrue
    elif condition = alwaysFalse then whenFalse
    elif sort = Boolean && whenTrue = alwaysTrue && whenFalse = alwaysFalse then condition
    elif sort = Boolean && whenTrue = alwaysFalse && whenFalse = alwaysTrue then negate terms condition
    else share terms sort $"(ite {condition} {whenTrue} {whenFalse})"

let private checkedArithmetic terms operation overflow left right =
    share terms Integer $"({operation} {left} {right})",
    negate terms (share terms Boolean $"({overflow} {left} {right})")

let private freshUnknown terms prefix () =
    terms.Unknowns <- terms.Unknowns + 1
    prefix + string terms.Unknowns

let private scalarAlgebra terms : ChecksTranslate.Algebra<string, string> =
    { True = alwaysTrue
      False = alwaysFalse
      Integer = integerConstant
      And = conjoin terms
      Or = disjoin terms
      Not = negate terms
      Xor = exclusiveOr terms
      BooleanChoice = choose terms Boolean
      IntegerChoice = choose terms Integer
      Add =
        fun left right ->
            if left = zero then right, alwaysTrue
            elif right = zero then left, alwaysTrue
            else checkedArithmetic terms "bvadd" "bvsaddo" left right
      Subtract =
        fun left right ->
            if left = right then zero, alwaysTrue
            elif right = zero then left, alwaysTrue
            else checkedArithmetic terms "bvsub" "bvssubo" left right
      Multiply =
        fun left right ->
            if left = zero || right = zero then zero, alwaysTrue
            elif left = one then right, alwaysTrue
            elif right = one then left, alwaysTrue
            else checkedArithmetic terms "bvmul" "bvsmulo" left right
      EqualInteger = fun left right -> if left = right then alwaysTrue else share terms Boolean $"(= {left} {right})"
      Less = fun left right -> if left = right then alwaysFalse else share terms Boolean $"(bvslt {left} {right})"
      FreshBoolean = freshUnknown terms "q"
      FreshInteger = freshUnknown terms "p"
      InputBoolean = fun slot -> $"v{slot}"
      InputInteger = fun slot -> $"v{slot}"
      Certainly =
        fun pathCondition condition ->
            if conjoin terms pathCondition condition = alwaysFalse then Some false
            elif conjoin terms pathCondition (negate terms condition) = alwaysFalse then Some true
            else None
      Assume = terms.Assumptions.Add
      Check = ignore
      LimitReason = fun _ -> None }

let private scriptPrefix terms (configuration: Z3) (plan: ChecksInput.Plan) violation =
    let declarations =
        [ for slot in 0 .. plan.Bits.Length - 1 ->
              let sort = if plan.Bits[slot] then Boolean else Integer
              $"(declare-const v{slot} {sortText sort})" ]
    let unknownDeclarations =
        [ for slot in 1 .. terms.Unknowns do
              yield $"(declare-const p{slot} {sortText Integer})"
              yield $"(declare-const q{slot} {sortText Boolean})" ]
    String.concat
        "\n"
        ([ "(set-option :timeout " + string configuration.Timeout + ")"; "(set-logic QF_BV)" ]
         @ declarations
         @ unknownDeclarations
         @ List.ofSeq terms.Bindings
         @ [ $"(assert {violation})" ])

type private Status =
    | Satisfiable
    | Unsatisfiable
    | Undecided
let private status (reply: string) =
    let matches word = Regex.Match(reply, $@"^\s*{word}\s*$", RegexOptions.Multiline).Success
    if matches "unsat" then Unsatisfiable
    elif matches "sat" then Satisfiable
    else Undecided

let private modelInputs (plan: ChecksInput.Plan) reply =
    plan.Bits
    |> Array.mapi (fun slot isBit ->
        let found = Regex.Match(reply, $@"\((v{slot})\s+(#x[0-9a-fA-F]+|true|false)\)")
        if not found.Success then raise (ChecksTranslate.Limitation "z3 returned no value for an input")
        let value = found.Groups[2].Value
        if isBit then (if value = "true" then 1L else 0L) else int64 (Convert.ToUInt64(value.Substring 2, 16)))

let private query configuration prefix (root: Definition) (plan: ChecksInput.Plan) hasFunctionInputs =
    let incomplete reason = Incomplete(root.Name, root.Body.Site, reason)
    match runZ3 configuration (prefix + "\n(check-sat)\n") with
    | Error reason -> incomplete reason
    | Ok reply ->
        match status reply with
        | Unsatisfiable -> Valid
        | Undecided -> incomplete "z3 could not decide the query within its time limit"
        | Satisfiable when hasFunctionInputs ->
            incomplete
                "arbitrary-function model admits a failure; no sampled concrete function reproduced it; try a smaller property"
        | Satisfiable when plan.Bits.Length = 0 -> Counterexample [||]
        | Satisfiable ->
            let requested = [ for slot in 0 .. plan.Bits.Length - 1 -> $"v{slot}" ] |> String.concat " "
            match runZ3 configuration (prefix + $"\n(check-sat)\n(get-value ({requested}))\n") with
            | Error reason -> incomplete reason
            | Ok reply -> Counterexample(modelInputs plan reply)

let private checkQuestion context configuration (root: Definition) plan =
    let terms =
        { Bindings = ResizeArray()
          Assumptions = ResizeArray()
          Shared = Dictionary()
          Negations = Dictionary()
          Conjuncts = Dictionary()
          Characters = 0
          Unknowns = 0 }
    try
        let question = ChecksTranslate.question (scalarAlgebra terms) context root plan
        let violation = conjoin terms question.Violation (terms.Assumptions |> Seq.fold (conjoin terms) alwaysTrue)
        if violation = alwaysFalse then
            Valid
        else
            query configuration (scriptPrefix terms configuration plan violation) root plan question.HasFunctionInputs
    with
    | ChecksTranslate.Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | ChecksTranslate.Limitation reason -> Incomplete(root.Name, root.Body.Site, reason)
    | error -> Incomplete(root.Name, root.Body.Site, "prover bug: z3 query failed: " + error.Message)

let solveWith inputRules summaries types configuration trusted reviewed opaque definitions root plan =
    let context: ChecksTranslate.Context =
        { Definitions = definitions
          Types = types
          Trusted = trusted
          Reviewed = reviewed
          Opaque = opaque
          Contracts = summaries
          InputRules = inputRules }
    checkQuestion context configuration root plan

let solve configuration trusted reviewed opaque definitions root plan =
    solveWith Map.empty Map.empty Map.empty configuration trusted reviewed opaque definitions root plan
