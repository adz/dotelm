/// Both proof backends answer the same checked-core question.
module Termacy.Elm.Compiler.ChecksOutcome

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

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

type Outcome =
    | Valid
    | Counterexample of int64 array
    | Incomplete of GlobalName * Site * Reason
