/// Formats one text, several files, or standard input. The compiler does the layout; this reads and writes the files.
module DotElm.Cli.Format

open System
open System.IO
open System.Text
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Programs

type TextOutcome = { Text: string; Left: string option; Problem: string option }

let private unread = "the compiler answer could not be read"

let private outcomeOf (original: string) (line: string) : TextOutcome =
    match line.Split('\t', StringSplitOptions.None) with
    | [| "file"; _; "text"; text |] -> { Text = Told.plain text; Left = None; Problem = None }
    | [| "file"; _; "left"; reason |] -> { Text = original; Left = Some(Told.plain reason); Problem = None }
    | [| "file"; _; "problem"; errors |] -> { Text = original; Left = None; Problem = Some(Told.plain errors) }
    | _ -> { Text = original; Left = None; Problem = Some unread }

let private formatTexts (files: (string * string) list) : Flow<Host, Never, TextOutcome list> =
    let allWith problem =
        files |> List.map (fun (_, original) -> { Text = original; Left = None; Problem = Some problem })
    if files.IsEmpty then
        Flow.succeed []
    else
        Native.alone files "formatted"
        |> Flow.map (fun answer ->
            let lines = answer.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
            if lines.Length = files.Length then
                List.map2 (fun (_, original) line -> outcomeOf original line) files lines
            else
                allWith unread)
        |> Flow.recover (allWith >> Flow.succeed)

/// Formats one text. A text that cannot be formatted safely comes back
/// unchanged with the reason in Left, or the compiler's error in Problem.
let formatText (text: string) : Flow<Host, Never, TextOutcome> = formatTexts [ "", text ] |> Flow.map List.head

type FileOutcome = { Path: string; Changed: bool; Left: string option; Problem: string option }

/// Each file is replaced only after its complete formatting and safety check succeed.
let formatFiles (baseDir: string) (check: bool) (files: string list) : Flow<Host, Never, FileOutcome list> = flow {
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
    let! formatted = formatTexts valid
    let formattedByPath = List.zip valid formatted |> List.map (fun ((path, _), outcome) -> path, outcome) |> Map.ofList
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
    "dotelm format --project DIR [--check] [FILE or DIR ...]\n"
    + "    Formats src/, checks/ and tests/, or the given files and folders.\n"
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

/// The Elm files in a folder, without those that tools put there. These are the folders that elm-format leaves out too.
let private under (folder: string) : Flow<Host, string, string list> =
    let isOfOthers (path: string) =
        Path.GetRelativePath(folder, path).Split Path.DirectorySeparatorChar
        |> Array.exists (fun part -> part = "elm-stuff" || part = "node_modules")
    FileSystem.getFiles folder "*.elm" SearchOption.AllDirectories
    |> Flow.map (
        Array.filter (isOfOthers >> not) >> Array.sortWith (fun one other -> String.CompareOrdinal(one, other))
    )
    |> Flow.map List.ofArray
    |> Flow.mapError string

/// The files that were given and those in the folders that were, or else all of the project's.
let private pathsOf (project: string option) (files: string list) : Flow<Host, string, string list> =
    match files, project with
    | [], Some project ->
        Project.checks project
        |> Flow.map (List.map (fun source -> Path.GetFullPath(Path.Combine(project, source.Path))))
        |> Flow.mapError string
    | _ ->
        files
        |> Flow.traverse (fun given -> flow {
            let path = Path.GetFullPath given
            let! isFolder = FileSystem.directoryExists path |> Flow.mapError string
            if isFolder then return! under path else return [ path ]
        })
        |> Flow.map (List.concat >> List.distinct)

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

let run (arguments: string list) : int =
    match request arguments with
    | None -> problem usage
    | Some Stdin ->
        let text = Host.live.Console.In.ReadToEnd()
        let outcome = formatText text |> Host.get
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
            match paths |> Flow.bind (formatFiles baseDir check >> Flow.widenError) |> Host.run with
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
