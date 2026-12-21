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
    let selected =
        source.Path.Replace('\\', '/').Split('/') |> Array.exists (fun part -> part = "checks" || part = "tests")
    match Parser.parseModule source.Text with
    | Ok tree ->
        selected
        || tree.Declarations
           |> List.exists (fun declaration ->
               match declaration.Value with
               | ConditionedValue _
               | InvariantDeclaration _ -> true
               | _ -> false)
    | Error _ -> false

type private Context = {
    Library: Generate.Library.Library
    Contents: Map<GlobalName, GlobalName>
    Lower: Session.Snapshot -> Map<ModuleId, Interface> -> Map<ModuleId, Module>
    Snapshot: Session.Snapshot
    Original: Map<ModuleId, Module>
    Own: Set<ModuleId>
    Baseline: Set<string>
    Options: Options
}

let private refused (sources: SourceFile list) (options: Options) =
    if options.Count < 1 || options.Count > 2000 then
        Some "Mutation count must be between 1 and 2000; reduce --count."
    elif not (List.exists hasClaims sources) then
        Some(
            "No proof conditions or checks/ properties were found. "
            + "Add requires, ensures, invariant or an exposed Bool property."
        )
    elif sources |> List.countBy _.Id |> List.exists (fun (_, count) -> count > 1) then
        Some "Module names must be unique across source roots. Rename a duplicate module."
    else
        None

let private failures (context: Context) original =
    try
        Checks.Checker(context.Library, context.Contents).Run(original, quick = not context.Options.Full).Answers
        |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Refuted)
        |> List.map (fun answer -> qualified answer.Property)
        |> Set.ofList
    with _ ->
        Set.empty

/// The answer for one changed program, from its audits, in order of how much each finding matters.
let private judge (context: Context) (audits: Mutations.Observation list) detail (unknowns: string list) =
    let refuted (audit: Mutations.Observation) = audit.Verdict = "Refuted"
    let any test = List.exists test audits
    match () with
    | _ when any (fun audit -> audit.Verdict = "Proved" && audit.Failure.IsSome) -> Some "SURVIVED-PROVED"
    | _ when any (fun audit -> audit.Reproduced = Some false) -> Some "FALSE-COUNTEREXAMPLE"
    | _ when detail <> "" -> Some "CHECKER-ERROR"
    | _ when any (fun audit -> audit.Problem <> "" || (refuted audit && audit.Reproduced.IsNone)) -> Some "UNVALIDATED"
    | _ when
        any (fun audit ->
            refuted audit && audit.Reproduced = Some true && not (context.Baseline.Contains audit.Property))
        ->
        Some "KILLED"
    | _ when any refuted -> Some "BASELINE-FAILS"
    | _ when not unknowns.IsEmpty -> Some "SURVIVED-UNKNOWN"
    | _ when audits.IsEmpty -> Some "NO-OBLIGATIONS"
    | _ -> None

/// Proves a changed program that compiles, and replays every answer in compiled code.
let private examine (context: Context) seed modules =
    let checker = Checks.Checker(context.Library, context.Contents)
    let mutable detail = ""
    let prove quick =
        try
            checker.Run(modules, quick = quick)
        with error ->
            detail <- error.Message
            { Checks.Report.Answers = []; Replayed = 0; Reused = 0; Notice = Some error.Message }
    let quick = prove true
    let complete = if context.Options.Full then prove false else quick
    let audit report tier = MutationReplay.audit context.Library context.Contents modules report seed tier
    let audits = audit quick "quick" @ (if context.Options.Full then audit complete "full" else [])
    let unknowns =
        complete.Answers
        |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Unknown)
        |> List.map _.Diagnostic.Found
    match judge context audits detail unknowns with
    | Some outcome -> outcome, detail, audits, unknowns
    | None ->
        let differences =
            MutationValues.compare
                context.Library
                context.Contents
                context.Own
                context.Original
                modules
                complete.Answers.Head
                seed
        let outcome =
            if differences |> List.exists (fun audit -> audit.Failure.IsSome) then "MISSED" else "POSSIBLY-EQUIVALENT"
        outcome, detail, audits @ differences, unknowns

let private attempt (context: Context) index (source: SourceFile) (change: Mutations.Change) =
    let watch = Stopwatch.StartNew()
    let snapshot, reply = Session.update 2L [ Session.Replace { source with Text = change.Source } ] context.Snapshot
    let outcome, detail, audits, unknowns =
        if reply.Diagnostics.IsEmpty then
            examine context (context.Options.Seed + index) (context.Lower snapshot reply.Interfaces)
        else
            "INVALID", Diagnostics.text reply.Diagnostics, [], []
    {
        Index = index
        File = source.Path
        Line = change.Line
        Column = change.Column
        Kind = change.Kind
        Before = change.Before
        After = change.After
        Source = change.Source
        Outcome = outcome
        Detail = detail
        Milliseconds = watch.ElapsedMilliseconds
        Audits = audits
        Unknowns = unknowns
    }

/// Tries changes in seeded order until `Count` of them compile.
let private campaign (context: Context) (sources: SourceFile list) =
    let candidates: (SourceFile * Mutations.Change) list = [
        for source in sources |> List.sortBy (fun (file: SourceFile) -> file.Path) do
            for change in Mutations.generate source.Text do
                yield source, change
    ]
    let selected = Mutations.spread (fun (file: SourceFile) -> file.Path) context.Options.Seed 2000 candidates
    let rec next valid index remaining found =
        match remaining with
        | (source, change) :: rest when valid < context.Options.Count ->
            let mutant = attempt context index source change
            let valid = if mutant.Outcome = "INVALID" then valid else valid + 1
            next valid (index + 1) rest (mutant :: found)
        | _ -> valid, List.rev found
    next 0 0 selected []

let run catalog library (sources: SourceFile list) (options: Options) =
    match refused sources options with
    | Some reason -> Error reason
    | None ->
        let snapshot, reply = Session.empty catalog |> Session.update 1L (List.map Session.Replace sources)
        if not reply.Diagnostics.IsEmpty then
            Error(Diagnostics.text reply.Diagnostics)
        else
            let lower snapshot interfaces =
                Session.modules snapshot
                |> Map.map (fun _ owner -> Lower.run (Bootstrap.meanings catalog) interfaces owner)
            let original = lower snapshot reply.Interfaces
            let context = {
                Library = library
                Contents = Bootstrap.contents catalog
                Lower = lower
                Snapshot = snapshot
                Original = original
                Own = sources |> List.map _.Id |> Set.ofList
                Baseline = Set.empty
                Options = options
            }
            let context = { context with Baseline = failures context original }
            let valid, mutants = campaign context sources
            Ok {
                Seed = options.Seed
                Requested = options.Count
                Valid = valid
                BaselineFailures = Set.toList context.Baseline
                Mutants = mutants
            }

let hasBugs report =
    report.Mutants
    |> List.exists (fun mutant ->
        List.contains mutant.Outcome [ "SURVIVED-PROVED"; "FALSE-COUNTEREXAMPLE"; "CHECKER-ERROR" ])

let json report =
    JsonSerializer.Serialize(
        {|
            version = 1
            seed = report.Seed
            requested = report.Requested
            valid = report.Valid
            baselineFailures = report.BaselineFailures
            mutants = report.Mutants
        |}
    )
    + "\n"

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
            | "POSSIBLY-EQUIVALENT" ->
                "may be equivalent: no bounded input distinguished it; not a proof of equivalence"
            | "SURVIVED-UNKNOWN" -> "unknown: no complete proof; not evidence that the conditions are sufficient"
            | "BASELINE-FAILS" -> "the original program already fails these conditions; excluded from the score"
            | other -> other.ToLowerInvariant() + ": " + mutant.Detail
        let place = $"{mutant.File}:{mutant.Line}:{mutant.Column}"
        lines.Add $"{place}: {mutant.Kind}: `{mutant.Before}` -> `{mutant.After}`: {explanation}"
        for audit in mutant.Audits do
            match audit.Failure with
            | Some failure -> lines.Add $"  {audit.Tier} {audit.Property}: {failure}"
            | None -> ()
    for label, key in [ "file", (fun mutant -> mutant.File); "kind", (fun mutant -> mutant.Kind) ] do
        lines.Add $"By {label}:"
        for name, mutants in report.Mutants |> List.groupBy key |> List.sortBy fst do
            let outcomes =
                mutants
                |> List.countBy _.Outcome
                |> List.sortBy fst
                |> List.map (fun (outcome, count) -> $"{outcome}={count}")
                |> String.concat ", "
            lines.Add $"  {name}: {outcomes}"
    String.concat "\n" lines + "\n"
