/// Reading, checking and writing a recording file.
module DotElm.Cli.RecordingFile

open System
open System.Text
open System.Text.Json
open System.Text.RegularExpressions
open System.Text.Json.Nodes
open Axial
open Axial.FileSystem
open DotElm.Cli.Host

type Scan = { Time: string; Inputs: string; Outputs: string option }
type Recording = { Start: string; Scans: Scan list }

let readLines (path: string) : Flow<Host, string, string list> = flow {
    let! there = FileSystem.fileExists path |> Flow.mapError string
    if not there then return! Error $"There is no recording file '{path}'."
    let! lines =
        FileSystem.readAllLines path
        |> Flow.mapError (fun problem -> $"The recording '{path}' could not be read: {problem}.")
    return List.ofArray lines
}

let private parseObject (line: string) : JsonElement option =
    try
        use document = JsonDocument.Parse line
        if document.RootElement.ValueKind = JsonValueKind.Object then Some(document.RootElement.Clone()) else None
    with :? JsonException ->
        None

let private textField (name: string) (element: JsonElement) =
    match element.TryGetProperty name with
    | true, value when value.ValueKind = JsonValueKind.String -> Some(value.GetString())
    | _ -> None

let private parseScan (path: string) (number: int) (line: string) : Result<Scan, string> =
    let bad = Error $"'{path}' is not a recording: line {number} is not a scan."
    match parseObject line with
    | Some element ->
        match textField "time" element, textField "inputs" element with
        | Some time, Some inputs ->
            let outputs =
                match element.TryGetProperty "outputs" with
                | false, _ -> Ok None
                | true, value when value.ValueKind = JsonValueKind.String -> Ok(Some(value.GetString()))
                | _ -> Error $"'{path}' is not a recording: line {number} has bad outputs."
            outputs |> Result.map (fun outputs -> { Time = time; Inputs = inputs; Outputs = outputs })
        | _ -> bad
    | None -> bad

let parse (path: string) (lines: string list) : Result<Recording, string> =
    let lines = lines |> List.rev |> List.skipWhile String.IsNullOrWhiteSpace |> List.rev
    match lines with
    | first :: rest ->
        match parseObject first with
        | Some element ->
            let version =
                match element.TryGetProperty "recording" with
                | true, value -> value.ValueKind = JsonValueKind.Number && value.GetDouble() = 1.0
                | _ -> false
            match textField "start" element, textField "ended" element, version with
            | Some start, Some _, true ->
                let scans = ResizeArray<Scan>()
                let mutable problem = None
                rest
                |> List.iteri (fun index line ->
                    if problem.IsNone then
                        match parseScan path (index + 2) line with
                        | Ok scan -> scans.Add scan
                        | Error reason -> problem <- Some reason)
                match problem with
                | Some reason -> Error reason
                | None -> Ok { Start = start; Scans = List.ofSeq scans }
            | _ -> Error $"'{path}' is not a recording."
        | None -> Error $"'{path}' is not a recording."
    | [] -> Error $"'{path}' is not a recording."

let private quoted = Regex("\"(?:\\\\.|[^\"\\\\])*\"|'(?:\\\\.|[^'\\\\])*'")
let private forbidden = Regex(@"<(?:function|internals)>|\b(?:NaN|Infinity)\b")

let checkValues (recording: Recording) : Result<Recording, string> =
    let values = [
        recording.Start
        for scan in recording.Scans do
            scan.Inputs
            yield! Option.toList scan.Outputs
    ]
    match
        values
        |> List.tryPick (fun value ->
            let found = forbidden.Match(quoted.Replace(value, "\"\"")) in
            if found.Success then Some found.Value else None)
    with
    | Some token -> Error $"The recording contains a value that is not an Elm literal here: {token}."
    | None -> Ok recording

let parseAndCheck (path: string) (lines: string list) = parse path lines |> Result.bind checkValues

let readFile (path: string) : Flow<Host, string, Recording> = flow {
    let! lines = readLines path
    match parseAndCheck path lines with
    | Error problem -> return! Error problem
    | Ok recording -> return recording
}

let encode (firstLine: string) (recording: Recording) =
    let scanJson (scan: Scan) =
        let node = JsonObject()
        node["time"] <- JsonValue.Create(scan.Time: string)
        node["inputs"] <- JsonValue.Create(scan.Inputs: string)
        match scan.Outputs with
        | Some outputs -> node["outputs"] <- JsonValue.Create(outputs: string)
        | None -> ()
        node.ToJsonString()
    String.Join("\n", firstLine :: [ for scan in recording.Scans -> scanJson scan ]) + "\n"

let write (path: string) (text: string) : Flow<Host, string, unit> =
    flow { do! Files.writeAtomic path (Encoding.UTF8.GetBytes text) } |> Flow.mapError string
