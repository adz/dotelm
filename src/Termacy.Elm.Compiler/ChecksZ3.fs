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

let private runZ3 (configuration: Z3) (script: string) : Result<string, string> =
    try
        let start = ProcessStartInfo(configuration.Path)
        start.ArgumentList.Add "-in"
        start.ArgumentList.Add "-memory:256"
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

            let sending =
                task {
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

                if child.ExitCode <> 0 then
                    Error("z3 failed: " + errors.Trim())
                else
                    Ok output
    with
    | :? System.ComponentModel.Win32Exception ->
        Error $"z3 was not found at {configuration.Path}; run scripts/restore-z3.sh or set TERMACY_Z3 to its path"
    | :? IOException as error -> Error("z3 could not run: " + error.Message)

let solveWith
    inputRules
    summaries
    types
    (configuration: Z3)
    trusted
    reviewed
    opaque
    definitions
    (root: Definition)
    (plan: ChecksInput.Plan)
    =
    let alwaysTrue, alwaysFalse = "true", "false"
    let mutable nextUnknown, termSize = 0, 0
    let bindings = ResizeArray<string>()
    let assumptions = ResizeArray<string>()
    let terms = Dictionary<string * string, string>()
    let negations = Dictionary<string, string>()
    let conjuncts = Dictionary<string, Set<string>>()

    let share sort (text: string) =
        if not (text.StartsWith "(") then
            text
        else
            match terms.TryGetValue((sort, text)) with
            | true, name -> name
            | _ ->
                termSize <- termSize + text.Length

                if termSize > 1048576 || bindings.Count >= 20000 then
                    raise (
                        ChecksTranslate.Limitation
                            "SMT term-size bound exhausted (1 MiB / 20000 terms); simplify the property"
                    )

                let name = $"s{bindings.Count}"
                bindings.Add $"(define-fun {name} () {sort} {text})"
                terms[(sort, text)] <- name
                name

    let negate value =
        if value = alwaysTrue then
            alwaysFalse
        elif value = alwaysFalse then
            alwaysTrue
        else
            match negations.TryGetValue value with
            | true, previous -> previous
            | _ ->
                let result = share "Bool" $"(not {value})"
                negations[result] <- value
                negations[value] <- result
                result

    let conjoin left right =
        if left = alwaysFalse || right = alwaysFalse then
            alwaysFalse
        elif left = alwaysTrue then
            right
        elif right = alwaysTrue || left = right then
            left
        else
            let parts value =
                match conjuncts.TryGetValue value with
                | true, found -> found
                | _ -> Set.singleton value

            let items = Set.union (parts left) (parts right)

            let hasContradiction =
                items
                |> Set.exists (fun item ->
                    match negations.TryGetValue item with
                    | true, inverse -> items.Contains inverse
                    | _ -> false)

            if hasContradiction then
                alwaysFalse
            else
                let result = share "Bool" $"(and {left} {right})"
                conjuncts[result] <- items
                result

    let disjoin left right =
        if left = alwaysTrue || right = alwaysTrue then alwaysTrue
        elif left = alwaysFalse then right
        elif right = alwaysFalse || left = right then left
        else share "Bool" $"(or {left} {right})"

    let exclusiveOr left right =
        if left = right then alwaysFalse
        elif left = alwaysTrue then negate right
        elif right = alwaysTrue then negate left
        elif left = alwaysFalse then right
        elif right = alwaysFalse then left
        else share "Bool" $"(xor {left} {right})"

    let choose sort condition whenTrue whenFalse =
        if whenTrue = whenFalse then
            whenTrue
        elif condition = alwaysTrue then
            whenTrue
        elif condition = alwaysFalse then
            whenFalse
        elif sort = "Bool" && whenTrue = alwaysTrue && whenFalse = alwaysFalse then
            condition
        elif sort = "Bool" && whenTrue = alwaysFalse && whenFalse = alwaysTrue then
            negate condition
        else
            share sort $"(ite {condition} {whenTrue} {whenFalse})"

    let integerConstant (value: int64) = $"(_ bv{uint64 value} 64)"
    let zero, one = integerConstant 0L, integerConstant 1L

    let checkedArithmetic operation overflow left right =
        share "(_ BitVec 64)" $"({operation} {left} {right})", negate (share "Bool" $"({overflow} {left} {right})")

    let freshUnknown prefix () =
        nextUnknown <- nextUnknown + 1
        prefix + string nextUnknown

    let algebra: ChecksTranslate.Algebra<string, string> =
        { True = alwaysTrue
          False = alwaysFalse
          Integer = integerConstant
          And = conjoin
          Or = disjoin
          Not = negate
          Xor = exclusiveOr
          BooleanChoice = choose "Bool"
          IntegerChoice = choose "(_ BitVec 64)"
          Add =
            fun left right ->
                if left = zero then right, alwaysTrue
                elif right = zero then left, alwaysTrue
                else checkedArithmetic "bvadd" "bvsaddo" left right
          Subtract =
            fun left right ->
                if left = right then zero, alwaysTrue
                elif right = zero then left, alwaysTrue
                else checkedArithmetic "bvsub" "bvssubo" left right
          Multiply =
            fun left right ->
                if left = zero || right = zero then zero, alwaysTrue
                elif left = one then right, alwaysTrue
                elif right = one then left, alwaysTrue
                else checkedArithmetic "bvmul" "bvsmulo" left right
          EqualInteger =
            fun left right ->
                if left = right then
                    alwaysTrue
                else
                    share "Bool" $"(= {left} {right})"
          Less =
            fun left right ->
                if left = right then
                    alwaysFalse
                else
                    share "Bool" $"(bvslt {left} {right})"
          FreshBoolean = freshUnknown "q"
          FreshInteger = freshUnknown "p"
          InputBoolean = fun slot -> $"v{slot}"
          InputInteger = fun slot -> $"v{slot}"
          Certainly =
            fun pathCondition condition ->
                if conjoin pathCondition condition = alwaysFalse then
                    Some false
                elif conjoin pathCondition (negate condition) = alwaysFalse then
                    Some true
                else
                    None
          Assume = assumptions.Add
          Check = ignore
          LimitReason = fun _ -> None }

    let context: ChecksTranslate.Context =
        { Definitions = definitions
          Types = types
          Trusted = trusted
          Reviewed = reviewed
          Opaque = opaque
          Contracts = summaries
          InputRules = inputRules }

    try
        let question = ChecksTranslate.question algebra context root plan

        let violation =
            conjoin question.Violation (assumptions |> Seq.fold conjoin alwaysTrue)

        if violation = alwaysFalse then
            Valid
        else
            let declarations =
                [ for slot in 0 .. plan.Bits.Length - 1 ->
                      if plan.Bits[slot] then
                          $"(declare-const v{slot} Bool)"
                      else
                          $"(declare-const v{slot} (_ BitVec 64))" ]

            let unknownDeclarations =
                [ for slot in 1..nextUnknown do
                      yield $"(declare-const p{slot} (_ BitVec 64))"
                      yield $"(declare-const q{slot} Bool)" ]

            let prefix =
                String.concat
                    "\n"
                    ([ "(set-option :timeout " + string configuration.Timeout + ")"
                       "(set-logic QF_BV)" ]
                     @ declarations
                     @ unknownDeclarations
                     @ List.ofSeq bindings
                     @ [ $"(assert {violation})" ])

            match runZ3 configuration (prefix + "\n(check-sat)\n") with
            | Error reason -> Incomplete(root.Name, root.Body.Site, reason)
            | Ok statusReply ->
                let isSatisfiable =
                    Regex.Match(statusReply, @"^\s*sat\s*$", RegexOptions.Multiline).Success

                let isUnsatisfiable =
                    Regex.Match(statusReply, @"^\s*unsat\s*$", RegexOptions.Multiline).Success

                if isUnsatisfiable then
                    Valid
                elif not isSatisfiable then
                    Incomplete(root.Name, root.Body.Site, "z3 could not decide the query within its time limit")
                elif question.HasFunctionInputs then
                    Incomplete(
                        root.Name,
                        root.Body.Site,
                        "arbitrary-function model admits a failure; no sampled concrete function reproduced it; try a smaller property"
                    )
                elif plan.Bits.Length = 0 then
                    Counterexample [||]
                else
                    let requested =
                        [ for slot in 0 .. plan.Bits.Length - 1 -> $"v{slot}" ] |> String.concat " "

                    match runZ3 configuration (prefix + $"\n(check-sat)\n(get-value ({requested}))\n") with
                    | Error reason -> Incomplete(root.Name, root.Body.Site, reason)
                    | Ok modelReply ->
                        let inputs =
                            plan.Bits
                            |> Array.mapi (fun slot isBit ->
                                let found = Regex.Match(modelReply, $@"\((v{slot})\s+(#x[0-9a-fA-F]+|true|false)\)")

                                if not found.Success then
                                    raise (ChecksTranslate.Limitation "z3 returned no value for an input")

                                let value = found.Groups[2].Value

                                if isBit then
                                    (if value = "true" then 1L else 0L)
                                else
                                    int64 (Convert.ToUInt64(value.Substring 2, 16)))

                        Counterexample inputs
    with
    | ChecksTranslate.Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | ChecksTranslate.Limitation reason -> Incomplete(root.Name, root.Body.Site, reason)
    | error -> Incomplete(root.Name, root.Body.Site, "prover bug: z3 query failed: " + error.Message)

let solve configuration trusted reviewed opaque definitions root plan =
    solveWith Map.empty Map.empty Map.empty configuration trusted reviewed opaque definitions root plan
