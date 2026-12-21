/// Shared deterministic evidence for verification fronts; legacy proof and mutation renderers stay independent.
module DotElm.Cli.Verification

open System
open System.Text.Json.Nodes
open DotElm.Compiler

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
    Diagnostic: Checking.Diagnostic
    Basis: string
    Dependencies: string list
    Seed: int option
    Arguments: string option
    Shrink: string option
    Diff: string option
    ExceptionReason: string option
}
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
    "Q005", "checking"
    "Q006", "unchecked"
    "Q007", "advisory"
]
let private state code = states |> List.tryFind (fst >> (=) code) |> Option.map snd |> Option.defaultValue "error"
let private kindName kind = kind.ToString().ToLowerInvariant()
let private unknown code = List.contains code [ "Q004"; "Q005"; "Q006" ]
let private succeeds code = unknown code || List.contains code [ "V001"; "Q001"; "Q007" ]
let private requestError report =
    report.RequestError
    |> Option.orElse (if report.Results.IsEmpty then Some "No tests or obligations found." else None)

let exitCode report =
    if (requestError report).IsSome then 2
    elif not report.Complete || report.Results |> List.exists (fun item -> not (succeeds item.Diagnostic.Code)) then 1
    else 0

let private releaseBlocks report =
    let resultBlocks item =
        let code = item.Diagnostic.Code
        let reviewed = item.ExceptionReason |> Option.exists (String.IsNullOrWhiteSpace >> not)
        let property = item.Kind = Kind.Proof || item.Kind = Kind.Fuzz
        let accepted = if unknown code then property && reviewed else succeeds code && item.ExceptionReason.IsNone
        if accepted then None else Some(item.Diagnostic.Id + ": " + code + ": " + item.Diagnostic.Found)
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
        "results",
        report.Results
        |> List.sortBy (fun item -> item.Diagnostic.Path, item.Diagnostic.Range.Start.Offset, item.Diagnostic.Id)
        |> Seq.map finding
        |> array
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

let text report =
    let rec lines prefix (node: JsonNode) =
        match node with
        | :? JsonObject as fields when fields.Count > 0 ->
            fields
            |> Seq.collect (fun field ->
                lines (if prefix = "" then field.Key else prefix + "." + field.Key) field.Value)
        | :? JsonArray as items when items.Count > 0 ->
            items |> Seq.mapi (fun index item -> lines ($"{prefix}[{index}]") item) |> Seq.concat
        | _ -> Seq.singleton (prefix, if isNull node then "null" else node.ToJsonString())
    lines "" (document report)
    |> Seq.sortBy (fun (name, value) ->
        if value <> "null" && (name.EndsWith(".arguments") || name.EndsWith(".diff")) then 0 else 1)
    |> Seq.map (fun (name, value) -> name + ": " + value)
    |> String.concat "\n"
    |> fun rendered -> rendered + "\n"
