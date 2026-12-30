/// Shared deterministic evidence for verification fronts; legacy proof and mutation renderers stay independent.
module DotElm.Cli.Verification

open System
open System.Text.Json.Nodes
open DotElm.Cli.Sources

[<RequireQualifiedAccess>]
type Kind =
    | Unit
    | Fuzz
    | Snapshot
    | Proof

[<RequireQualifiedAccess>]
type Scope =
    | All
    | Selected of string

type Limits = {
    EvaluationMilliseconds: int
    MemoryBytes: int64
    OutputBytes: int
    FuzzMilliseconds: int
    ShrinkMilliseconds: int
}
type Options = { Seed: int; Count: int; Bridge: string; SizeSchedule: string; Limits: Limits }
type Work = {
    Replayed: int option
    Generated: int option
    Admitted: int option
    Rejected: int option
    Reused: int option
}
type Finding = {
    Kind: Kind
    Diagnostic: Sources.Diagnostic
    Basis: string
    Dependencies: string list
    Seed: int option
    Arguments: string option
    Shrink: string option
    Diff: string option
    ExceptionReason: string option
    Refused: bool
}
/// What is known of a test whose cases all passed.
type Passed = { Results: Finding list; Slowest: int64 }
type Report = {
    Scope: Scope
    SourceFingerprint: string option
    ConfigurationFingerprint: string option
    Options: Options
    Complete: bool
    Results: Finding list
    Work: Work
    Artifacts: string list
    Next: string list
    RequestError: string option
}

let defaults = {
    Seed = 0
    Count = 100
    Bridge = "elm-explorations/test@1.2.1/dotelm-1"
    SizeSchedule = "upstream-1.2.1"
    Limits = {
        EvaluationMilliseconds = 5000
        MemoryBytes = 268435456L
        OutputBytes = 16384
        FuzzMilliseconds = 2000
        ShrinkMilliseconds = 2000
    }
}

let private states = [
    "V001", "passed"
    "V002", "failed"
    "V003", "crashed"
    "V004", "timeout"
    "V005", "not-run"
    "V006", "skipped"
    "V007", "missing"
    "V008", "changed"
    "V009", "inconsistent"
    "V010", "invalid-approval"
    "V011", "invalid-suite"
    "V012", "infrastructure"
    "Q001", "proved"
    "Q002", "refuted"
    "Q003", "prover-bug"
    "Q004", "sampled"
    "Q006", "unchecked"
    "Q007", "advisory"
]
let state code = states |> List.tryFind (fst >> (=) code) |> Option.map snd |> Option.defaultValue "error"
let private kindName kind =
    match kind with
    | Kind.Unit -> "unit"
    | Kind.Fuzz -> "fuzz"
    | Kind.Snapshot -> "snapshot"
    | Kind.Proof -> "proof"
let private unknown code = List.contains code [ "Q004"; "Q006" ]
let private succeeds code = unknown code || List.contains code [ "V001"; "Q001"; "Q007" ]
let private requestError report =
    report.RequestError
    |> Option.orElse (if report.Results.IsEmpty then Some "No tests or obligations found." else None)

let exitCode report =
    if (requestError report).IsSome then
        2
    elif
        not report.Complete
        || report.Results |> List.exists (fun item -> item.Refused || not (succeeds item.Diagnostic.Code))
    then
        1
    else
        0

let private releaseBlocks report =
    let resultBlocks item =
        let code = item.Diagnostic.Code
        let reviewed = item.ExceptionReason |> Option.exists (String.IsNullOrWhiteSpace >> not)
        // A fuzz test that passed is a test, not a claim that still needs a proof.
        let sampled = item.Kind = Kind.Fuzz && code = "Q004"
        let accepted =
            if sampled then true
            elif unknown code then item.Kind = Kind.Proof && reviewed
            else succeeds code && item.ExceptionReason.IsNone
        if accepted && not item.Refused then
            None
        else
            Some(item.Diagnostic.Id + ": " + code + ": " + item.Diagnostic.Found)
    [
        yield! requestError report |> Option.toList
        if not report.Complete then "Verification did not complete."
        if report.Scope <> Scope.All then "A selected run cannot authorize an unfiltered release."
        yield! report.Results |> List.choose resultBlocks
    ]

let releaseDecision report = (releaseBlocks report).IsEmpty

let private string (value: string) : JsonNode = JsonValue.Create value
let private number (value: int) : JsonNode = JsonValue.Create value
let private large (value: int64) : JsonNode = JsonValue.Create value
let private truth (value: bool) : JsonNode = JsonValue.Create value
let private optional render value = value |> Option.map render |> Option.defaultValue null
let private array items : JsonNode = JsonArray(Array.ofSeq items)
let private strings items = items |> Seq.map string |> array
let private object fields : JsonNode =
    let node = JsonObject()
    for name, value in fields do
        node.Add(name, value)
    node
let private position (point: Position) =
    object [ "offset", number point.Offset; "line", number point.Line; "column", number point.Column ]
let private range (place: SourceRange) = object [ "start", position place.Start; "end", position place.End ]

let private finding item =
    let diagnostic = item.Diagnostic
    object [
        "id", string diagnostic.Id
        "kind", string (kindName item.Kind)
        "status", string (state diagnostic.Code)
        "code", string diagnostic.Code
        "path", string diagnostic.Path
        "range", range diagnostic.Range
        "expected", string diagnostic.Expected
        "found", string diagnostic.Found
        "hint", string diagnostic.Hint
        "basis", string item.Basis
        "dependencies", strings item.Dependencies
        "seed", optional number item.Seed
        "arguments", optional string item.Arguments
        "shrink", optional string item.Shrink
        "diff", optional string item.Diff
        "exceptionReason", optional string item.ExceptionReason
        "related",
        diagnostic.Related
        |> Seq.map (fun place ->
            object [ "path", string place.Path; "range", range place.Range; "message", string place.Message ])
        |> array
    ]

let private options settings =
    let limits = settings.Limits
    object [
        "seed", number settings.Seed
        "count", number settings.Count
        "bridge", string settings.Bridge
        "sizeSchedule", string settings.SizeSchedule
        "limits",
        object [
            "evaluationMilliseconds", number limits.EvaluationMilliseconds
            "memoryBytes", large limits.MemoryBytes
            "outputBytes", number limits.OutputBytes
            "fuzzMilliseconds", number limits.FuzzMilliseconds
            "shrinkMilliseconds", number limits.ShrinkMilliseconds
        ]
    ]

let private counts results =
    let count predicate = results |> List.filter predicate |> List.length |> number
    object [
        "total", number results.Length
        "byKind",
        [ Kind.Unit; Kind.Fuzz; Kind.Snapshot; Kind.Proof ]
        |> List.map (fun kind -> kindName kind, count (fun item -> item.Kind = kind))
        |> object
        "byStatus",
        (states |> List.map snd) @ [ "error" ]
        |> List.map (fun status -> status, count (fun item -> state item.Diagnostic.Code = status))
        |> object
    ]

let ordered report =
    report.Results
    |> List.sortBy (fun item -> item.Diagnostic.Path, item.Diagnostic.Range.Start.Offset, item.Diagnostic.Id)

let private document report =
    let scope =
        match report.Scope with
        | Scope.All -> object [ "kind", string "all"; "test", null ]
        | Scope.Selected selected -> object [ "kind", string "selected"; "test", string selected ]
    let decision =
        match exitCode report with
        | 2 -> "invalid-request"
        | 1 -> "failed"
        | _ when report.Results |> List.exists (fun item -> unknown item.Diagnostic.Code) -> "warnings"
        | _ -> "passed"
    object [
        "version", number 2
        "scope", scope
        "sourceFingerprint", optional string report.SourceFingerprint
        "configurationFingerprint", optional string report.ConfigurationFingerprint
        "options", options report.Options
        "complete", truth report.Complete
        "results", ordered report |> Seq.map finding |> array
        "counts", counts report.Results
        "work",
        object [
            "replayed", optional number report.Work.Replayed
            "generated", optional number report.Work.Generated
            "admitted", optional number report.Work.Admitted
            "rejected", optional number report.Work.Rejected
            "reused", optional number report.Work.Reused
        ]
        "artifacts", strings report.Artifacts
        "next", strings report.Next
        "requestError", optional string (requestError report)
        "decision", string decision
        "exitCode", number (exitCode report)
        "release", object [ "accepted", truth (releaseDecision report); "blocking", strings (releaseBlocks report) ]
    ]

let json report = (document report).ToJsonString() + "\n"

/// What a count of each state is called in the summary.
let private counted = [
    "passed", "passed"
    "failed", "failed"
    "crashed", "crashed"
    "timeout", "timed out or ran out of memory or output"
    "not-run", "still to do"
    "skipped", "skipped"
    "missing", "without an approved snapshot"
    "changed", "different from the approved snapshot"
    "inconsistent", "not reproduced"
    "invalid-approval", "with an invalid approval"
    "invalid-suite", "not a valid suite"
    "infrastructure", "not run because of a problem in dotelm"
    "proved", "proved"
    "refuted", "disproved"
    "prover-bug", "stopped by a prover bug"
    "unchecked", "not checked"
    "advisory", "proved without depending on the code"
    "error", "not compiled"
]

let indented (value: string) = value.TrimEnd().Split '\n' |> Seq.map (fun line -> ("    " + line).TrimEnd())

/// Nothing is said about what passed, except in the counts.
let private detail item =
    let diagnostic = item.Diagnostic
    let place = diagnostic.Range.Start
    let quiet = List.contains diagnostic.Code [ "V001"; "Q001" ] || (item.Kind = Kind.Fuzz && diagnostic.Code = "Q004")
    [
        if not quiet then
            let position = $"{diagnostic.Path}:{place.Line}:{place.Column}"
            // A source error has no name that a person could use.
            let name = if state diagnostic.Code = "error" then "" else ": " + diagnostic.Id
            $"{position}: {diagnostic.Code}: {state diagnostic.Code}{name}"
            yield! indented diagnostic.Found
            for arguments in Option.toList item.Arguments do
                yield! indented ("with " + arguments)
            for shrink in Option.toList item.Shrink do
                yield! indented shrink
            for diff in Option.toList item.Diff do
                yield! indented diff
            // A test's hint would repeat the last line of the report; a source error's says what to change.
            if state diagnostic.Code = "error" then yield! indented ("expected " + diagnostic.Expected)
            if state diagnostic.Code = "error" || item.Kind = Kind.Proof then yield! indented diagnostic.Hint
            for related in diagnostic.Related do
                $"    {related.Path}:{related.Range.Start.Line}:{related.Range.Start.Column}: {related.Message}"
            ""
    ]

let private summary report =
    let states = report.Results |> List.countBy (fun item -> state item.Diagnostic.Code) |> Map.ofList
    let tests = report.Results |> List.forall (fun item -> item.Kind = Kind.Unit || item.Kind = Kind.Fuzz)
    let noun = if tests then "test" else "result"
    let count = report.Results.Length
    let cases = if report.Options.Count = 1 then "1 case" else $"{report.Options.Count} cases"
    let parts = [
        for name, words in counted do
            match Map.tryFind name states with
            | Some number -> $"{number} {words}"
            | None -> ()
        match Map.tryFind "sampled" states with
        | Some number -> $"{number} passed on samples ({cases} by default, seed {report.Options.Seed}; not proved)"
        | None -> ()
    ]
    let plural = if count = 1 then "" else "s"
    $"""{count} {noun}{plural}: {String.Join(", ", parts)}"""

/// For a person: what did not pass and why, then the counts. JSON has every fact.
let text report =
    [
        match requestError report with
        | Some message -> "error: " + message
        | None ->
            yield! ordered report |> Seq.collect detail
            summary report
            for path in report.Artifacts do
                "Not used by any test: " + path
            if not report.Complete then "The run did not finish."
            if exitCode report <> 0 then "Run one test again with --test and its name."
    ]
    |> String.concat "\n"
    |> fun rendered -> rendered + "\n"
