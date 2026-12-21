/// Mutation testing is advisory about conditions, but a reproduced wrong proof is a checker bug.
module Termacy.Elm.Compiler.MutationTesting

open System.Diagnostics
open System.Text.Json
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

type Options = { Count: int; Seed: int; Full: bool }
let defaults = { Count = 50; Seed = 217; Full = false }
type Mutant = {
    Index: int
    File: string
    Line: int
    Column: int
    Kind: string
    Before: string
    After: string
    Source: string
    Outcome: string
    Detail: string
    Milliseconds: int64
    Audits: Mutations.Observation list
    Unknowns: string list
}
type Report = { Seed: int; Requested: int; Valid: int; BaselineFailures: string list; Mutants: Mutant list }

let private qualified (name: GlobalName) = String.concat "." (name.Module.Name @ [ name.Name ])
let private hasClaims (source: SourceFile) =
    let selected = source.Path.Replace('\\', '/').Split('/') |> Array.exists (fun part -> part = "checks" || part = "tests")
    match Parser.parseModule source.Text with
    | Ok tree -> selected || tree.Declarations |> List.exists (fun declaration -> match declaration.Value with ConditionedValue _ | InvariantDeclaration _ -> true | _ -> false)
    | Error _ -> false

let run catalog library (sources: SourceFile list) options =
    if options.Count < 1 || options.Count > 2000 then Error "Mutation count must be between 1 and 2000; reduce --count."
    elif not (List.exists hasClaims sources) then Error "No proof conditions or checks/ properties were found. Add requires, ensures, invariant or an exposed Bool property."
    elif sources |> List.countBy _.Id |> List.exists (fun (_, count) -> count > 1) then Error "Module names must be unique across source roots. Rename a duplicate module."
    else
        let snapshot, reply = Session.empty catalog |> Session.update 1L (List.map Session.Replace sources)
        if not reply.Diagnostics.IsEmpty then Error(Diagnostics.text reply.Diagnostics)
        else
            let lower snapshot interfaces = Session.modules snapshot |> Map.map (fun _ owner -> Lower.run (Bootstrap.meanings catalog) interfaces owner)
            let original = lower snapshot reply.Interfaces
            let contents = Bootstrap.contents catalog
            let baseline =
                try Checks.Checker(library, contents).Run(original, quick = not options.Full).Answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Refuted) |> List.map (fun answer -> qualified answer.Property) |> Set.ofList
                with _ -> Set.empty
            let candidates = [ for source in sources |> List.sortBy _.Path do for change in Mutations.generate source.Text do yield source, change ]
            let selected = Mutations.spread (fun source -> source.Path) options.Seed 2000 candidates
            let results = ResizeArray<Mutant>()
            let mutable valid = 0
            for index, (source, change) in List.indexed selected do
              if valid < options.Count then
                let watch = Stopwatch.StartNew()
                let changedSnapshot, changedReply = Session.update 2L [ Session.Replace { source with Text = change.Source } ] snapshot
                let mutable outcome = "INVALID"
                let mutable detail = Diagnostics.text changedReply.Diagnostics
                let mutable audits = []
                let mutable unknowns = []
                if changedReply.Diagnostics.IsEmpty then
                    valid <- valid + 1
                    let modules = lower changedSnapshot changedReply.Interfaces
                    let checker = Checks.Checker(library, contents)
                    let prove quick =
                        try checker.Run(modules, quick = quick)
                        with error ->
                            detail <- error.Message
                            { Checks.Report.Answers = []; Replayed = 0; Reused = 0; Notice = Some error.Message }
                    let quick = prove true
                    let complete = if options.Full then prove false else quick
                    audits <- MutationReplay.audit library contents modules quick (options.Seed + index) "quick"
                    if options.Full then audits <- audits @ MutationReplay.audit library contents modules complete (options.Seed + index) "full"
                    unknowns <- complete.Answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Unknown) |> List.map _.Diagnostic.Found
                    let falseProofs = audits |> List.exists (fun audit -> audit.Verdict = "Proved" && audit.Failure.IsSome)
                    let falseFailures = audits |> List.exists (fun audit -> audit.Reproduced = Some false)
                    if falseProofs then outcome <- "SURVIVED-PROVED"
                    elif falseFailures then outcome <- "FALSE-COUNTEREXAMPLE"
                    elif detail <> "" then outcome <- "CHECKER-ERROR"
                    elif audits |> List.exists (fun audit -> audit.Problem <> "" || (audit.Verdict = "Refuted" && audit.Reproduced.IsNone)) then outcome <- "UNVALIDATED"
                    elif audits |> List.exists (fun audit -> audit.Verdict = "Refuted" && audit.Reproduced = Some true && not (baseline.Contains audit.Property)) then outcome <- "KILLED"
                    elif audits |> List.exists (fun audit -> audit.Verdict = "Refuted") then outcome <- "BASELINE-FAILS"
                    elif not unknowns.IsEmpty then outcome <- "SURVIVED-UNKNOWN"
                    elif audits.IsEmpty then outcome <- "NO-OBLIGATIONS"
                    else
                        let differences = MutationValues.compare library contents (sources |> List.map _.Id |> Set.ofList) original modules complete.Answers.Head (options.Seed + index)
                        audits <- audits @ differences
                        if differences |> List.exists (fun audit -> audit.Failure.IsSome) then outcome <- "MISSED"
                        else outcome <- "POSSIBLY-EQUIVALENT"
                results.Add { Index = index; File = source.Path; Line = change.Line; Column = change.Column; Kind = change.Kind; Before = change.Before; After = change.After; Source = change.Source; Outcome = outcome; Detail = detail; Milliseconds = watch.ElapsedMilliseconds; Audits = audits; Unknowns = unknowns }
            Ok { Seed = options.Seed; Requested = options.Count; Valid = valid; BaselineFailures = Set.toList baseline; Mutants = List.ofSeq results }

let hasBugs report = report.Mutants |> List.exists (fun mutant -> List.contains mutant.Outcome [ "SURVIVED-PROVED"; "FALSE-COUNTEREXAMPLE"; "CHECKER-ERROR" ])

let json report = JsonSerializer.Serialize({| version = 1; seed = report.Seed; requested = report.Requested; valid = report.Valid; baselineFailures = report.BaselineFailures; mutants = report.Mutants |}) + "\n"

let text report =
    let lines = ResizeArray<string>()
    lines.Add $"Mutation seed {report.Seed}: {report.Valid} valid mutants, {report.Mutants.Length} candidates."
    for mutant in report.Mutants do
        let explanation =
            match mutant.Outcome with
            | "SURVIVED-PROVED" -> "PROVER BUG: answered proved, but compiled code fails"
            | "FALSE-COUNTEREXAMPLE" -> "PROVER BUG: the reported counterexample does not reproduce"
            | "MISSED" -> "conditions too weak: changed behavior passed every checked condition"
            | "KILLED" -> "caught: a condition fails and its counterexample reproduces"
            | "POSSIBLY-EQUIVALENT" -> "may be equivalent: no bounded input distinguished it; not a proof of equivalence"
            | "SURVIVED-UNKNOWN" -> "unknown: no complete proof; not evidence that the conditions are sufficient"
            | "BASELINE-FAILS" -> "the original program already fails these conditions; excluded from the score"
            | other -> other.ToLowerInvariant() + ": " + mutant.Detail
        lines.Add $"{mutant.File}:{mutant.Line}:{mutant.Column}: {mutant.Kind}: `{mutant.Before}` -> `{mutant.After}`: {explanation}"
        for audit in mutant.Audits do
            match audit.Failure with Some failure -> lines.Add $"  {audit.Tier} {audit.Property}: {failure}" | None -> ()
    for label, key in [ "file", (fun mutant -> mutant.File); "kind", (fun mutant -> mutant.Kind) ] do
        lines.Add $"By {label}:"
        for name, mutants in report.Mutants |> List.groupBy key |> List.sortBy fst do
            let outcomes = mutants |> List.countBy _.Outcome |> List.sortBy fst |> List.map (fun (outcome, count) -> $"{outcome}={count}") |> String.concat ", "
            lines.Add $"  {name}: {outcomes}"
    String.concat "\n" lines + "\n"
