/// What was found about the rules and promises of a program.
module DotElm.Cli.Checks

open DotElm.Cli.Sources

[<RequireQualifiedAccess>]
type Reason =
    | DiagramBudget of nodes: int * decisions: int
    | TermBudget of characters: int * terms: int
    | NeedsExtensionalModel
    | QuickTimeBudget
    | QuickCompilationBudget
    | SolverTimeout
    | SolverUndecided
    | FunctionModelUnconfirmed
    | Unsupported of string
    | SolverFailure of string
    | ProverBug of string

module Reason =
    let text =
        function
        | Reason.DiagramBudget(nodes, decisions) ->
            let limits = $"{nodes} nodes / {decisions} cached decisions"
            $"Boolean diagram work or quick-time budget exhausted ({limits})"
        | Reason.TermBudget(characters, terms) ->
            let mebibyte = 1048576
            $"SMT term-size bound exhausted ({characters / mebibyte} MiB / {terms} terms); simplify the property"
        | Reason.NeedsExtensionalModel -> "arbitrary function inputs require the extensional z3 model"
        | Reason.QuickTimeBudget -> "quick request time budget exhausted"
        | Reason.QuickCompilationBudget -> "quick request compilation-work budget exhausted; use a full check"
        | Reason.SolverTimeout -> "z3 exceeded its per-property time limit"
        | Reason.SolverUndecided -> "z3 could not decide the query within its time limit"
        | Reason.FunctionModelUnconfirmed ->
            "arbitrary-function model admits a failure; no sampled concrete function reproduced it; "
            + "try a smaller property"
        | Reason.Unsupported detail
        | Reason.SolverFailure detail -> detail
        | Reason.ProverBug detail -> "prover bug: " + detail

    /// A z3 time-out in the quick tier only means the full tier, with more time, has not run yet.
    let inTier quick reason =
        match reason with
        | Reason.SolverTimeout when quick -> Reason.QuickTimeBudget
        | other -> other

    let isDeferred =
        function
        | Reason.QuickTimeBudget
        | Reason.QuickCompilationBudget -> true
        | _ -> false

    let isBug =
        function
        | Reason.ProverBug _ -> true
        | _ -> false

[<RequireQualifiedAccess>]
type Verdict =
    | Proved
    | Refuted
    | Unknown

    override this.ToString() =
        match this with
        | Proved -> "Proved"
        | Refuted -> "Refuted"
        | Unknown -> "Unknown"

    /// As it stands in a sentence.
    member this.Word = this.ToString().ToLowerInvariant()

type Answer = {
    Property: GlobalName
    Verdict: Verdict
    Counterexample: string option
    Diagnostic: Diagnostic
    Samples: int
    /// The samples that met what the rule requires. Others say nothing about it.
    Met: int
    Bound: int option
    Reason: Reason option
    /// Proved checks the proof used as lemmas: it stands only while each of them is proved.
    Lemmas: GlobalName list
    /// Whether the proof made sure itself of each promise that it uses, so that no other answer can take it back.
    StandsAlone: bool
}

type Report = { Answers: Answer list; Replayed: int; Reused: int; Notice: string option }

let text (report: Report) =
    let notice = report.Notice |> Option.map (fun n -> n + "\n") |> Option.defaultValue ""
    notice + (report.Answers |> List.map _.Diagnostic |> Diagnostics.text)
let json lineAt (report: Report) =
    let notice =
        report.Notice
        |> Option.map (fun n -> ",\"notice\":" + System.Text.Json.JsonSerializer.Serialize n)
        |> Option.defaultValue ""
    let diagnostics = report.Answers |> List.map _.Diagnostic |> Diagnostics.jsonArray lineAt
    $"{{\"version\":1{notice},\"diagnostics\":{diagnostics}}}\n"
