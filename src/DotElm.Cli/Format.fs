/// Runs the pinned elm-format for one text, for several files, or for standard input. Everything
/// else in the tool asks for Elm in the one standard layout, and this is the only place that runs
/// the program.
module DotElm.Cli.Format

open System
open System.IO
open System.Text
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Programs

let elmFormat (formatter: string option) = Bundled.find formatter "elm-format" "elm-format"
let private version = "--elm-version=0.19"

let private missing (path: string) =
    $"elm-format was not found at {path}; run scripts/restore-elm-format.sh or set DOTELM_FORMATTER to its path"

// ---- Running elm-format

let private runElmFormat (formatter: string option) (text: string) : Flow<Host, string, string> =
    let path = elmFormat formatter
    Tools.run path [ "--stdin"; version ] AppContext.BaseDirectory text
    |> Flow.map Encoding.UTF8.GetString
    |> Flow.mapError (function
        | Tools.Problem.Refused errors -> errors
        | Tools.Problem.NotStarted _ -> missing path
        | Tools.Problem.Interrupted reason -> "elm-format could not run: " + reason)

let private formatSettled (formatter: string option) (text: string) : Flow<Host, Never, string * string option> =
    let rec settle remaining current =
        if remaining = 0 then
            Flow.succeed (current, None)
        else
            runElmFormat formatter current
            |> Flow.foldFlow
                (fun output -> if output = current then Flow.succeed (current, None) else settle (remaining - 1) output)
                (fun problem -> Flow.succeed (current, Some problem))
    settle 3 text

// ---- Asking the compiler about texts

type private Before =
    | Skipped of string
    | Problem of string
    | Ready of string

type TextOutcome = { Text: string; Left: string option; Problem: string option }

type private Stage =
    | Done of TextOutcome
    | NeedsAfter of string * string * string

let private unread = "the compiler answer could not be read"

let private decodeLine (line: string) =
    match line.Split('\t', StringSplitOptions.None) with
    | [| "file"; path; kind; payload |] -> Some(Told.plain path, kind, Told.plain payload)
    | _ -> None

let private beforeLines (answer: string) =
    answer.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> Array.choose decodeLine |> List.ofArray

let private parseBefore (count: int) (answer: string) : Before list =
    let entries = beforeLines answer
    if entries.Length <> count then
        List.replicate count (Problem unread)
    else
        entries
        |> List.map (fun (_, kind, payload) ->
            match kind with
            | "skipped" -> Skipped payload
            | "problem" -> Problem payload
            | "ready" -> Ready payload
            | _ -> Problem unread)

let private askBefore (files: (string * string) list) : Flow<Host, Never, Result<string, string>> =
    Native.alone files "commented" |> Flow.map Ok |> Flow.recover (Error >> Flow.succeed)

let private askAfter (files: (string * string) list) : Flow<Host, Never, Result<string, string>> =
    Native.alone files "ruled" |> Flow.map Ok |> Flow.recover (Error >> Flow.succeed)

let private parseAfter (pending: (int * string * string * string) list) (answer: string) : (int * TextOutcome) list =
    let entries = beforeLines answer
    if entries.Length <> pending.Length then
        pending
        |> List.map (fun (index, _, original, _) -> index, { Text = original; Left = None; Problem = Some unread })
    else
        List.zip pending entries
        |> List.map (fun ((index, _, original, _), (_, kind, payload)) ->
            match kind with
            | "text" -> index, { Text = payload; Left = None; Problem = None }
            | "left" -> index, { Text = original; Left = Some payload; Problem = None }
            | _ -> index, { Text = original; Left = None; Problem = Some unread })

let private stageFile (formatter: string option) ((path, original), before) : Flow<Host, Never, Stage> =
    match before with
    | Skipped reason -> Flow.succeed (Done { Text = original; Left = Some reason; Problem = None })
    | Problem message -> Flow.succeed (Done { Text = original; Left = None; Problem = Some message })
    | Ready protectedText ->
        formatSettled formatter protectedText
        |> Flow.map (fun (formatted, problem) ->
            match problem with
            | Some reason -> Done { Text = original; Left = None; Problem = Some reason }
            | None -> NeedsAfter(path, original, formatted))

let private pendingOf (stages: Stage list) =
    stages
    |> List.indexed
    |> List.choose (fun (index, stage) ->
        match stage with
        | NeedsAfter(path, original, formatted) -> Some(index, path, original, formatted)
        | Done _ -> None)

let private completePending (pending: (int * string * string * string) list) =
    if pending.IsEmpty then
        Flow.succeed []
    else
        let inputs = pending |> List.collect (fun (_, path, original, formatted) -> [ path, original; path, formatted ])
        askAfter inputs
        |> Flow.map (function
            | Error reason ->
                pending
                |> List.map (fun (index, _, original, _) ->
                    index, { Text = original; Left = None; Problem = Some reason })
            | Ok answer -> parseAfter pending answer)

let private formatTexts
    (formatter: string option)
    (files: (string * string) list)
    : Flow<Host, Never, TextOutcome list> =
    flow {
        let! beforeAnswer = askBefore files
        match beforeAnswer with
        | Error reason ->
            return files |> List.map (fun (_, original) -> { Text = original; Left = None; Problem = Some reason })
        | Ok answer ->
            let befores = parseBefore files.Length answer
            let! stages = List.zip files befores |> Flow.traverse (stageFile formatter)
            let! afterOutcomes = pendingOf stages |> completePending
            let doneStages =
                stages
                |> List.indexed
                |> List.choose (fun (index, stage) ->
                    match stage with
                    | Done outcome -> Some(index, outcome)
                    | NeedsAfter _ -> None)
            let all = Map.ofList (doneStages @ afterOutcomes)
            return
                files
                |> List.mapi (fun index (_, original) ->
                    Map.tryFind index all
                    |> Option.defaultValue { Text = original; Left = None; Problem = Some unread })
    }

/// Formats one text with elm-format --stdin. A text that cannot be formatted safely comes back
/// unchanged with the reason in Left, or the compiler's error in Problem.
let formatText (formatter: string option) (text: string) : Flow<Host, Never, TextOutcome> =
    formatTexts formatter [ "", text ] |> Flow.map List.head

type FileOutcome = { Path: string; Changed: bool; Left: string option; Problem: string option }

/// Each file is replaced only after its complete formatting and safety check succeed.
let formatFiles
    (formatter: string option)
    (baseDir: string)
    (check: bool)
    (files: string list)
    : Flow<Host, Never, FileOutcome list> =
    flow {
        let! read =
            files
            |> Flow.traverse (fun path ->
                FileSystem.readAllText (Path.Combine(baseDir, path))
                |> Flow.map (fun text -> path, Ok text)
                |> Flow.recover (fun problem -> Flow.succeed (path, Error(string problem))))
        let valid =
            read
            |> List.choose (fun (path, result) ->
                match result with
                | Ok text -> Some(path, text)
                | Error _ -> None)
        let! formatted = formatTexts formatter valid
        let formattedByPath =
            List.zip valid formatted |> List.map (fun ((path, _), outcome) -> path, outcome) |> Map.ofList
        let outcomes =
            read
            |> List.map (fun (path, result) ->
                match result with
                | Error problem -> { Path = path; Changed = false; Left = None; Problem = Some problem }, None
                | Ok original ->
                    let outcome = Map.find path formattedByPath
                    let changed = original <> outcome.Text && outcome.Problem.IsNone && outcome.Left.IsNone
                    {
                        Path = path
                        Changed = changed
                        Left = outcome.Left
                        Problem = outcome.Problem |> Option.map (fun problem -> path + ": " + problem)
                    },
                    (if changed && not check then Some(path, outcome.Text) else None))
        return!
            outcomes
            |> Flow.traverse (fun (outcome, write) ->
                match write with
                | None -> Flow.succeed outcome
                | Some(path, text) ->
                    Replacing.text (Path.Combine(baseDir, path)) text
                    |> Flow.map (fun () -> outcome)
                    |> Flow.recover (fun problem ->
                        Flow.succeed { Path = path; Changed = false; Left = None; Problem = Some problem }))
    }

// ---- The command line

let private usage =
    "dotelm format --project DIR [--check] [FILE ...]\n"
    + "    Formats src/, checks/ and tests/, or the given files, with the pinned elm-format.\n"
    + "dotelm format --stdin\n    Formats standard input to standard output."

let private problem (message: string) =
    Say.asideLine (message.TrimEnd())
    2

type private Request =
    | Stdin
    | Files of check: bool * project: string option * files: string list

let private request (arguments: string list) =
    if List.contains "--stdin" arguments then
        Some Stdin
    else
        let rec read check project files =
            function
            | "--check" :: rest -> read true project files rest
            | "--project" :: dir :: rest -> read check (Some dir) files rest
            | arg :: rest when not (arg.StartsWith("-", StringComparison.Ordinal)) ->
                read check project (arg :: files) rest
            | [] -> Some(Files(check, project, List.rev files))
            | _ -> None
        read false None [] arguments

let private note (outcomes: FileOutcome list) =
    for reason in outcomes |> List.choose _.Left |> List.distinct do
        Say.asideLine $"Skipped files that cannot be formatted safely: {reason}."

let private writeProblems (outcomes: FileOutcome list) =
    for outcome in outcomes do
        match outcome.Problem with
        | Some problem -> Say.asideLine problem
        | None -> ()

// ---- Converting conditions and comments

type private Conversion =
    | ToComments
    | FromComments

let private readFramed (answer: string) (count: int) : string list =
    let rec loop (position: int) remaining found =
        if remaining = 0 then
            List.rev found
        else
            let lineEnd = answer.IndexOf('\n', position)
            let line = answer.Substring(position, lineEnd - position)
            let length = Int32.Parse(line.Substring(line.LastIndexOf ' ' + 1))
            let contentStart = lineEnd + 1
            let content =
                if contentStart + length <= answer.Length then
                    answer.Substring(contentStart, length)
                else
                    answer.Substring contentStart
            loop (contentStart + length + 1) (remaining - 1) (content :: found)
    loop 0 count []

let private splitConverted (files: (string * string) list) (answer: string) : (string * string) list =
    match files with
    | [ (path, _) ] -> [ path, answer ]
    | _ ->
        let contents = readFramed answer files.Length
        List.zip (List.map fst files) contents

let private convertTexts
    (conversion: Conversion)
    (files: (string * string) list)
    : Flow<Host, Never, Result<(string * string) list, string>> =
    let wish =
        match conversion with
        | ToComments -> "converted --to-comments"
        | FromComments -> "converted --from-comments"
    Native.alone files wish
    |> Flow.map (fun answer -> Ok(splitConverted files answer))
    |> Flow.recover (fun reason ->
        if reason.StartsWith("error\t", StringComparison.Ordinal) then
            let lines =
                Told.read reason
                |> List.map (fun diagnostic ->
                    let place =
                        if String.IsNullOrEmpty diagnostic.Path then
                            $"{diagnostic.Range.Start.Line}:{diagnostic.Range.Start.Column}: "
                        else
                            $"{diagnostic.Path}:{diagnostic.Range.Start.Line}:{diagnostic.Range.Start.Column}: "
                    place + $"expected {diagnostic.Expected}; found {diagnostic.Found}. {diagnostic.Hint}")
                |> String.concat "\n"
            Flow.succeed (Error lines)
        else
            Flow.succeed (Error reason))

let private convertUsage = "dotelm convert (--to-comments | --from-comments) (--project DIR | FILE ... | --stdin)"

/// The files that were given, or else all of the project's.
let private pathsOf (project: string option) (files: string list) : Flow<Host, string, string list> =
    match files, project with
    | [], Some project ->
        Project.checks project
        |> Flow.map (List.map (fun source -> Path.GetFullPath(Path.Combine(project, source.Path))))
        |> Flow.mapError string
    | _ -> Flow.succeed (List.map Path.GetFullPath files)

/// Replaces the files, unless one of them has errors, and gives those that changed.
let private convertFiles
    (conversion: Conversion)
    (check: bool)
    (project: string option)
    (files: string list)
    : Flow<Host, string, string list> =
    flow {
        let! paths = pathsOf project files
        let! originals = paths |> Flow.traverse (fun path -> FileSystem.readAllText path |> Flow.mapError string)
        let inputs = List.zip paths originals
        let! converted = convertTexts conversion inputs |> Flow.widenError
        match converted with
        | Error errors -> return! Error errors
        | Ok outputs ->
            let changed =
                List.zip inputs outputs
                |> List.choose (fun ((path, original), (_, made)) ->
                    if original <> made then Some(path, made) else None)
            if not check then
                // One that cannot be written does not keep the others from it.
                let! written =
                    changed
                    |> Flow.traverse (fun (path, text) ->
                        Replacing.text path text |> Flow.map Ok |> Flow.recover (Error >> Flow.succeed))
                let problems =
                    written
                    |> List.choose (function
                        | Error problem -> Some problem
                        | Ok() -> None)
                if not problems.IsEmpty then return! Error(String.concat "\n" problems)
            return List.map fst changed
    }

let convert (arguments: string list) : int =
    let direction =
        match List.contains "--to-comments" arguments, List.contains "--from-comments" arguments with
        | true, false -> Some ToComments
        | false, true -> Some FromComments
        | _ -> None
    match
        direction,
        request (
            arguments |> List.filter (fun argument -> argument <> "--to-comments" && argument <> "--from-comments")
        )
    with
    | Some conversion, Some Stdin ->
        let original = Host.live.Console.In.ReadToEnd()
        match convertTexts conversion [ "", original ] |> Host.run with
        | Ok(Ok [ (_, converted) ]) ->
            Say.text converted
            0
        | Ok(Ok _) -> 1
        | Ok(Error errors) ->
            Say.asideLine errors
            1
        | Error never -> Never.absurd never
    | Some conversion, Some(Files(check, project, files)) when not files.IsEmpty || project.IsSome ->
        match convertFiles conversion check project files |> Host.run with
        | Error problem ->
            Say.asideLine problem
            1
        | Ok changed ->
            if check then changed |> List.iter Say.line
            if check && not changed.IsEmpty then 1 else 0
    | _ -> problem convertUsage

let run (formatter: string option) (arguments: string list) : int =
    match request arguments with
    | None -> problem usage
    | Some Stdin ->
        let text = Host.live.Console.In.ReadToEnd()
        let outcome = formatText formatter text |> Host.get
        Say.text outcome.Text
        match outcome.Problem with
        | Some problem ->
            Say.asideLine problem
            1
        | None ->
            match outcome.Left with
            | Some reason -> Say.asideLine $"Skipped: {reason}."
            | None -> ()
            0
    | Some(Files(check, project, files)) ->
        if files.IsEmpty && project.IsNone then
            problem usage
        else
            // Names are shown as they are in the project, or as they were given.
            let baseDir = if files.IsEmpty then project.Value else ""
            let paths =
                if files.IsEmpty then
                    Project.checks baseDir |> Flow.map (List.map _.Path) |> Flow.mapError string
                else
                    pathsOf None files
            match paths |> Flow.bind (formatFiles formatter baseDir check >> Flow.widenError) |> Host.run with
            | Error problem ->
                Say.asideLine problem
                1
            | Ok outcomes ->
                note outcomes
                writeProblems outcomes
                if check then
                    for outcome in outcomes do
                        if outcome.Changed then Say.line outcome.Path
                let failed = outcomes |> List.exists _.Problem.IsSome
                let differs = outcomes |> List.exists _.Changed
                if failed || (check && differs) then 1 else 0
