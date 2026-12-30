/// The release gate: a release build needs every condition and check proved. A property that is not proved may be
/// released only when release-exceptions.json lists it with a reason, and that list is reviewed by a person; a
/// property that fails always blocks the build.
module DotElm.Cli.ReleaseGate

open System.IO
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host

/// The file beside elm.json, a JSON array of { "property": "Module.name", "reason": "..." }.
[<Literal>]
let FileName = "release-exceptions.json"

let private qualified (name: Sources.GlobalName) = String.concat "." (name.Module.Name @ [ name.Name ])

let private approved (text: string) : Result<Map<string, string>, string> =
    try
        use document = JsonDocument.Parse text
        [
            for item in document.RootElement.EnumerateArray() do
                let text (field: string) =
                    match item.TryGetProperty field with
                    | true, value when value.ValueKind = JsonValueKind.String -> value.GetString()
                    | _ -> ""
                yield text "property", text "reason"
        ]
        |> fun entries ->
            match entries |> List.tryFind (fun (property, reason) -> property = "" || reason.Trim() = "") with
            | Some(property, _) -> Error $"{FileName}: every entry needs a property and a reason (entry '{property}')."
            | None -> Ok(Map.ofList entries)
    with
    | :? JsonException
    | :? System.InvalidOperationException ->
        Error $"{FileName} must be a JSON array of {{ \"property\": ..., \"reason\": ... }} objects."

/// The approved exceptions by property, or why the file cannot be read.
let read (project: string) : Flow<Host, string, Map<string, string>> = flow {
    let path = Path.Combine(project, FileName)
    let! there = FileSystem.fileExists path |> Flow.mapError string
    if there then
        let! text = FileSystem.readAllText path |> Flow.mapError string
        return! approved text
    else
        return Map.empty
}

/// The lines that block the release, or the approved exceptions to name in its output. An exception for a property
/// that is proved, or that no longer exists, blocks too, so the list only keeps what is still needed.
let judge (answers: Checks.Answer list) (exceptions: Map<string, string>) : Result<string list, string list> =
    let line (answer: Checks.Answer) = $"{qualified answer.Property}: {answer.Diagnostic.Found}"
    let failing = answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Refuted) |> List.map line
    let refused = answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Refused)
    let refusals = refused |> List.map (_.Diagnostic >> Checks.refusalText)
    let open' = answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Unknown)
    let unapproved =
        open'
        |> List.filter (fun answer -> not (exceptions.ContainsKey(qualified answer.Property)))
        |> List.map (fun answer -> line answer + $" (not proved; prove it, or list it in {FileName} with a reason)")
    let stillOpen = open' @ refused |> List.map (fun answer -> qualified answer.Property) |> Set.ofList
    let stale =
        exceptions
        |> Map.toList
        |> List.filter (fun (property, _) -> not (stillOpen.Contains property))
        |> List.map (fun (property, _) -> $"{property}: listed in {FileName} but no longer unproved; remove it")
    match failing @ refusals @ unapproved @ stale with
    | [] ->
        Ok(
            open'
            |> List.map (fun answer ->
                let name = qualified answer.Property
                $"{name}: released unproved, approved: {exceptions[name]}"
                + $" (tested on {answer.Met} cases, not proved)")
        )
    | blocking -> Error blocking

/// What stands behind a release: answers by verdict, the generated cases run in compiled code, and the counterexamples
/// replayed there. Printed with every release build, so "nothing failed" is never an unstated zero.
let evidence (report: Checks.Report) =
    let count verdict = report.Answers |> List.filter (fun answer -> answer.Verdict = verdict) |> List.length
    let cases = report.Answers |> List.sumBy _.Samples
    $"Release evidence: {count Checks.Verdict.Proved} proved, {count Checks.Verdict.Unknown} tested not proved, "
    + $"{count Checks.Verdict.Refuted} failing; {cases} generated cases ran in compiled code; "
    + (if report.Replayed = 1 then "1 counterexample replayed" else $"{report.Replayed} counterexamples replayed")
