/// Runs the pinned elm-format for one text, for several files, or for standard input. Everything
/// else in the tool asks for Elm in the one standard layout, and this is the only place that runs
/// the program.
module Termacy.Elm.Cli.Format

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open Termacy.Elm.Compiler

let private elmFormat = lazy (Bundled.find "TERMACY_ELM_FORMAT" "elm-format" "elm-format")
let private version = "--elm-version=0.19"

let private missing path =
    $"elm-format was not found at {path}; run scripts/restore-elm-format.sh or set TERMACY_ELM_FORMAT to its path"

// ---- Running elm-format

let private runElmFormat (input: string option) (arguments: string list) (working: string) :
    Result<int * string * string, string> =
    let start = ProcessStartInfo(elmFormat.Value, UseShellExecute = false, WorkingDirectory = working)
    start.RedirectStandardOutput <- true
    start.RedirectStandardError <- true
    if input.IsSome then start.RedirectStandardInput <- true
    for argument in arguments do start.ArgumentList.Add argument
    use proc = new Process(StartInfo = start)
    try
        if not (proc.Start()) then Error "elm-format did not start"
        else
            // Read both pipes concurrently so a full pipe can never deadlock, and only then write
            // standard input, so a large file cannot block on a full output pipe.
            let outputTask = proc.StandardOutput.ReadToEndAsync()
            let errorTask = proc.StandardError.ReadToEndAsync()
            match input with
            | Some text -> proc.StandardInput.Write text; proc.StandardInput.Close()
            | None -> ()
            proc.WaitForExit()
            Ok(proc.ExitCode, outputTask.GetAwaiter().GetResult(), errorTask.GetAwaiter().GetResult())
    with
    | :? System.ComponentModel.Win32Exception -> Error (missing elmFormat.Value)
    | :? IOException as error -> Error ("elm-format could not run: " + error.Message)

// ---- Saying what the compiler says

type private Classification = Foreign | CommentInExposing | ProofConditions | ParseFailed of Error list | Ready

/// elm-format drops a comment inside `exposing (..)` in the module header, so a file with one is
/// left as it is rather than lose it.
let private commentInsideExposeAll (text: string) (tree: Module) =
    match tree.Header.Value.Exposing.Value with
    | ExposeAll ->
        let range = tree.Header.Value.Exposing.Range
        tree.Comments |> List.exists (fun comment ->
            comment.Range.Start.Offset >= range.Start.Offset && comment.Range.End.Offset <= range.End.Offset)
    | Explicit _ -> false

let private classify (text: string) =
    match Parser.parseModule text with
    | Ok tree when tree.Header.Value.Kind = ModuleKind.Foreign -> Foreign
    | Ok tree when commentInsideExposeAll text tree -> CommentInExposing
    | Ok tree when tree.Declarations |> List.exists (fun declaration -> match declaration.Value with ConditionedValue _ | InvariantDeclaration _ -> true | _ -> false) -> ProofConditions
    | Ok _ -> Ready
    | Error errors -> ParseFailed errors

let private errorText (path: string option) (errors: Error list) =
    errors
    |> List.map (fun error ->
        match path with
        | Some path ->
            $"{path}:{error.Range.Start.Line}:{error.Range.Start.Column}: "
            + $"expected {error.Expected}; found {error.Found}. {error.Hint}"
        | None -> string error)
    |> String.concat "\n"

type TextOutcome = { Text: string; Left: string option; Problem: string option }

/// Formats one text with elm-format --stdin. A text that cannot be formatted safely comes back
/// unchanged with the reason in Left, or the compiler's error in Problem.
let formatText (text: string) : TextOutcome =
    match classify text with
    | Foreign -> { Text = text; Left = Some "foreign module"; Problem = None }
    | CommentInExposing -> { Text = text; Left = Some "comment inside exposing (..)"; Problem = None }
    | ProofConditions -> { Text = text; Left = Some "proof conditions require comment conversion"; Problem = None }
    | ParseFailed errors -> { Text = text; Left = None; Problem = Some (errorText None errors) }
    | Ready ->
        // elm-format 0.8.8 needs a second pass on a few old doc comments, so run until it is a
        // fixed point. Almost every file settles in one pass.
        let rec settle remaining current =
            if remaining = 0 then { Text = current; Left = None; Problem = None }
            else
                match runElmFormat (Some current) [ "--stdin"; version ] (Directory.GetCurrentDirectory()) with
                | Error problem -> { Text = current; Left = None; Problem = Some problem }
                | Ok(exit, output, errors) when exit = 0 ->
                    if output = current then { Text = output; Left = None; Problem = None }
                    else settle (remaining - 1) output
                | Ok(_, _, errors) -> { Text = current; Left = None; Problem = Some (errors.Trim()) }
        settle 3 text

type FileOutcome = { Path: string; Changed: bool; Left: string option; Problem: string option }

let private differingPaths (output: string) : Result<Set<string>, string> =
    try
        use document = JsonDocument.Parse output
        document.RootElement.EnumerateArray()
        |> Seq.choose (fun item ->
            match item.TryGetProperty "path" with
            | true, path -> Some (path.GetString())
            | _ -> None)
        |> Set.ofSeq
        |> Ok
    with :? JsonException -> Error ("elm-format --validate gave unreadable output: " + output)

/// Formats or checks several files (paths relative to baseDir) in one elm-format run. A file that
/// does not parse, cannot be read, or cannot be formatted safely is never given to elm-format.
let formatFiles (baseDir: string) (check: bool) (files: string list) : Result<FileOutcome list, string> =
    let read path =
        try Ok (File.ReadAllText (Path.Combine(baseDir, path)))
        with :? IOException | :? UnauthorizedAccessException as error -> Error error.Message
    let judge path =
        let base' = { Path = path; Changed = false; Left = None; Problem = None }
        match read path with
        | Error problem -> { base' with Problem = Some problem }
        | Ok text ->
            match classify text with
            | Foreign -> { base' with Left = Some "foreign module" }
            | CommentInExposing -> { base' with Left = Some "comment inside exposing (..)" }
            | ProofConditions -> { base' with Left = Some "proof conditions require comment conversion" }
            | ParseFailed errors -> { base' with Problem = Some (errorText (Some path) errors) }
            | Ready -> base'
    let outcomes = files |> List.map judge
    let ready = [ for outcome in outcomes do if outcome.Left.IsNone && outcome.Problem.IsNone then outcome.Path ]
    if List.isEmpty ready then Ok outcomes
    elif check then
        match runElmFormat None ([ version; "--validate" ] @ ready) baseDir with
        | Error problem -> Error problem
        | Ok(_, output, errors) when not (String.IsNullOrWhiteSpace errors) -> Error (errors.Trim())
        | Ok(_, output, _) ->
            differingPaths output |> Result.map (fun changed ->
                outcomes |> List.map (fun outcome ->
                    if Set.contains outcome.Path changed then { outcome with Changed = true } else outcome))
    else
        let original = ready |> List.map (fun path -> path, File.ReadAllText(Path.Combine(baseDir, path))) |> Map.ofList
        let rec settle remaining =
            let before =
                ready |> List.map (fun path -> path, File.ReadAllText(Path.Combine(baseDir, path))) |> Map.ofList
            match runElmFormat None ([ version; "--yes" ] @ ready) baseDir with
            | Error problem -> Error problem
            | Ok(exit, _, errors) when exit <> 0 -> Error (errors.Trim())
            | Ok _ ->
                let changedThisRun =
                    ready
                    |> List.filter (fun path -> before[path] <> File.ReadAllText(Path.Combine(baseDir, path)))
                    |> Set.ofList
                if remaining > 1 && not (Set.isEmpty changedThisRun) then settle (remaining - 1)
                else
                    let changed =
                        ready
                        |> List.filter (fun path -> original[path] <> File.ReadAllText(Path.Combine(baseDir, path)))
                        |> Set.ofList
                    Ok(outcomes |> List.map (fun outcome ->
                        if Set.contains outcome.Path changed then { outcome with Changed = true } else outcome))
        settle 3

// ---- The command line

let private usage =
    "termacy-elm format --project DIR [--check] [FILE ...]\n"
    + "    Formats src/, checks/ and tests/, or the given files, with the pinned elm-format.\n"
    + "termacy-elm format --stdin\n    Formats standard input to standard output."

let private problem (message: string) =
    eprintfn "%s" (message.TrimEnd())
    2

type private Request = Stdin | Files of check: bool * project: string option * files: string list

let private request (arguments: string list) =
    if List.contains "--stdin" arguments then Some Stdin
    else
        let rec read check project files = function
            | "--check" :: rest -> read true project files rest
            | "--project" :: dir :: rest -> read check (Some dir) files rest
            | arg :: rest when not (arg.StartsWith("-", StringComparison.Ordinal)) ->
                read check project (arg :: files) rest
            | [] -> Some(Files(check, project, List.rev files))
            | _ -> None
        read false None [] arguments

let private note (outcomes: FileOutcome list) =
    for reason in outcomes |> List.choose _.Left |> List.distinct do
        eprintfn "Skipped files that cannot be formatted safely: %s." reason

let private writeProblems (outcomes: FileOutcome list) =
    for outcome in outcomes do
        match outcome.Problem with Some problem -> eprintfn "%s" problem | None -> ()

let run (arguments: string list) : int =
    match request arguments with
    | None -> problem usage
    | Some Stdin ->
        let text = Console.In.ReadToEnd()
        let outcome = formatText text
        printf "%s" outcome.Text
        match outcome.Problem with
        | Some problem -> eprintfn "%s" problem; 1
        | None ->
            match outcome.Left with
            | Some reason -> eprintfn "Skipped: %s." reason
            | None -> ()
            0
    | Some(Files(check, project, files)) ->
        match files, project with
        | [], None -> problem usage
        | _ ->
            let baseDir =
                match files with
                | [] -> Path.GetFullPath project.Value
                | _ -> Directory.GetCurrentDirectory()
            let paths =
                match files with
                | [] -> Project.checks baseDir |> List.map _.Path
                | _ -> files |> List.map Path.GetFullPath
            match formatFiles baseDir check paths with
            | Error problem -> eprintfn "%s" problem; 1
            | Ok outcomes ->
                note outcomes
                writeProblems outcomes
                if check then
                    for outcome in outcomes do if outcome.Changed then printfn "%s" outcome.Path
                let failed = outcomes |> List.exists _.Problem.IsSome
                let differs = outcomes |> List.exists _.Changed
                if failed || (check && differs) then 1 else 0
