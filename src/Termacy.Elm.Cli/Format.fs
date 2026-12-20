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

let private runElmFormat
    (input: string option)
    (arguments: string list)
    (working: string)
    : Result<int * string * string, string> =
    let start = ProcessStartInfo(elmFormat.Value, UseShellExecute = false, WorkingDirectory = working)
    start.RedirectStandardOutput <- true
    start.RedirectStandardError <- true
    if input.IsSome then start.RedirectStandardInput <- true
    for argument in arguments do
        start.ArgumentList.Add argument
    use proc = new Process(StartInfo = start)
    try
        if not (proc.Start()) then
            Error "elm-format did not start"
        else
            // Read both pipes concurrently so a full pipe can never deadlock, and only then write
            // standard input, so a large file cannot block on a full output pipe.
            let outputTask = proc.StandardOutput.ReadToEndAsync()
            let errorTask = proc.StandardError.ReadToEndAsync()
            match input with
            | Some text ->
                proc.StandardInput.Write text
                proc.StandardInput.Close()
            | None -> ()
            proc.WaitForExit()
            Ok(proc.ExitCode, outputTask.GetAwaiter().GetResult(), errorTask.GetAwaiter().GetResult())
    with
    | :? System.ComponentModel.Win32Exception -> Error(missing elmFormat.Value)
    | :? IOException as error -> Error("elm-format could not run: " + error.Message)

// ---- Saying what the compiler says

type private Classification =
    | Foreign
    | CommentInExposing
    | ProofConditions
    | ParseFailed of Error list
    | Ready

/// elm-format drops a comment inside `exposing (..)` in the module header, so a file with one is
/// left as it is rather than lose it.
let private commentInsideExposeAll (text: string) (tree: Module) =
    match tree.Header.Value.Exposing.Value with
    | ExposeAll ->
        let range = tree.Header.Value.Exposing.Range
        tree.Comments
        |> List.exists (fun comment ->
            comment.Range.Start.Offset >= range.Start.Offset && comment.Range.End.Offset <= range.End.Offset)
    | Explicit _ -> false

let private classify (text: string) =
    match Parser.parseModule text with
    | Ok tree when tree.Header.Value.Kind = ModuleKind.Foreign -> Foreign
    | Ok tree when commentInsideExposeAll text tree -> CommentInExposing
    | Ok tree when
        tree.Declarations
        |> List.exists (fun declaration ->
            match declaration.Value with
            | ConditionedValue _
            | InvariantDeclaration _ -> true
            | _ -> false)
        ->
        ProofConditions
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

type private ProtectedCondition = { Range: SourceRange; Indentation: int; Lines: string array; IsInvariant: bool }

let private restoreConditions (blocks: Map<string, ProtectedCondition>) (formatted: string) =
    let seen = Collections.Generic.HashSet<string>()
    let restored = ResizeArray<string>()
    for line in formatted.Split '\n' do
        let marker = line.Trim()
        match Map.tryFind marker blocks with
        | None -> restored.Add line
        | Some block ->
            seen.Add marker |> ignore
            // elm-format treats a top-level placeholder comment as a separate declaration.
            // An invariant belongs to the preceding type instead, without declaration spacing.
            while block.IsInvariant && restored.Count > 0 && String.IsNullOrWhiteSpace restored[restored.Count - 1] do
                restored.RemoveAt(restored.Count - 1)
            let indentation = line.Length - line.TrimStart().Length
            for originalLine in block.Lines do
                let content = originalLine.TrimStart(' ', '\t')
                let before = originalLine.Length - content.Length
                restored.Add(
                    if content = "" then "" else String(' ', max 0 (indentation + before - block.Indentation)) + content
                )
    if seen.Count <> blocks.Count then Error "elm-format lost a proof placeholder" else Ok(String.concat "\n" restored)

let private protectConditions (text: string) (tree: Module) =
    let lines = text.Replace("\r\n", "\n").Split '\n'
    let mutable prefix = "-- TERMACY_PROOF_"
    while text.Contains(prefix, StringComparison.Ordinal) do
        prefix <- prefix + "_"
    let invariants =
        tree.Declarations
        |> List.choose (fun declaration ->
            match declaration.Value with
            | InvariantDeclaration _ -> Some declaration.Range.Start.Line
            // every other form: only invariants attach directly to a type.
            | _ -> None)
        |> Set.ofList
    let blocks =
        Conditions.ranges tree
        |> List.mapi (fun index range ->
            prefix + string index,
            {
                Range = range
                Indentation = range.Start.Column - 1
                Lines = lines[range.Start.Line - 1 .. range.End.Line - 1]
                IsInvariant = invariants.Contains range.Start.Line
            })
        |> Map.ofList
    let starts =
        blocks
        |> Map.toList
        |> List.map (fun (marker, block) ->
            block.Range.Start.Line - 1, (marker, block.Range.End.Line, block.Indentation))
        |> Map.ofList
    let protectedLines = ResizeArray<string>()
    let mutable index = 0
    while index < lines.Length do
        match Map.tryFind index starts with
        | Some(marker, finish, indentation) ->
            protectedLines.Add(String(' ', indentation) + marker)
            index <- finish
        | None ->
            protectedLines.Add lines[index]
            index <- index + 1
    String.concat "\n" protectedLines, restoreConditions blocks

/// Formats one text with elm-format --stdin. A text that cannot be formatted safely comes back
/// unchanged with the reason in Left, or the compiler's error in Problem.
let rec formatText (text: string) : TextOutcome =
    match classify text with
    | Foreign -> { Text = text; Left = Some "foreign module"; Problem = None }
    | CommentInExposing -> { Text = text; Left = Some "comment inside exposing (..)"; Problem = None }
    | ProofConditions ->
        let tree = Parser.parseModule text |> Result.defaultWith (fun _ -> invalidOp "classified source did not parse")
        let protectedText, restore = protectConditions text tree
        let formatted = formatText protectedText
        let unchanged reason = { Text = text; Left = Some reason; Problem = None }
        match formatted.Problem, restore formatted.Text with
        | Some problem, _ -> unchanged problem
        | None, Error reason -> unchanged reason
        | None, Ok restored ->
            match Parser.parseModule restored with
            | Ok after when SyntaxMeaning.equivalent text tree restored after -> {
                Text = restored
                Left = None
                Problem = None
              }
            | _ -> unchanged "elm-format would change the parsed tree; original left unchanged"
    | ParseFailed errors -> { Text = text; Left = None; Problem = Some(errorText None errors) }
    | Ready ->
        // elm-format 0.8.8 needs a second pass on a few old doc comments, so run until it is a
        // fixed point. Almost every file settles in one pass.
        let rec settle remaining current =
            if remaining = 0 then
                { Text = current; Left = None; Problem = None }
            else
                match runElmFormat (Some current) [ "--stdin"; version ] (Directory.GetCurrentDirectory()) with
                | Error problem -> { Text = current; Left = None; Problem = Some problem }
                | Ok(exit, output, errors) when exit = 0 ->
                    if output = current then
                        { Text = output; Left = None; Problem = None }
                    else
                        settle (remaining - 1) output
                | Ok(_, _, errors) -> { Text = current; Left = None; Problem = Some(errors.Trim()) }
        settle 3 text

type FileOutcome = { Path: string; Changed: bool; Left: string option; Problem: string option }

/// Each file is replaced only after its complete formatting and safety check succeed.
let formatFiles (baseDir: string) (check: bool) (files: string list) : Result<FileOutcome list, string> =
    let one path =
        let initial = { Path = path; Changed = false; Left = None; Problem = None }
        try
            let fullPath = Path.Combine(baseDir, path)
            let text = File.ReadAllText fullPath
            let outcome = formatText text
            let changed = text <> outcome.Text && outcome.Problem.IsNone && outcome.Left.IsNone
            if changed && not check then File.WriteAllText(fullPath, outcome.Text)
            {
                initial with
                    Changed = changed
                    Left = outcome.Left
                    Problem = outcome.Problem |> Option.map (fun problem -> path + ": " + problem)
            }
        with
        | :? IOException
        | :? UnauthorizedAccessException as error -> { initial with Problem = Some error.Message }
    Ok(List.map one files)

// ---- The command line

let private usage =
    "termacy-elm format --project DIR [--check] [FILE ...]\n"
    + "    Formats src/, checks/ and tests/, or the given files, with the pinned elm-format.\n"
    + "termacy-elm format --stdin\n    Formats standard input to standard output."

let private problem (message: string) =
    eprintfn "%s" (message.TrimEnd())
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
        eprintfn "Skipped files that cannot be formatted safely: %s." reason

let private writeProblems (outcomes: FileOutcome list) =
    for outcome in outcomes do
        match outcome.Problem with
        | Some problem -> eprintfn "%s" problem
        | None -> ()

let convert (arguments: string list) : int =
    let usage = "termacy-elm convert (--to-comments | --from-comments) (--project DIR | FILE ... | --stdin)"
    let direction =
        match List.contains "--to-comments" arguments, List.contains "--from-comments" arguments with
        | true, false -> Some Conditions.toComments
        | false, true -> Some Conditions.fromComments
        | _ -> None
    match
        direction,
        request (
            arguments |> List.filter (fun argument -> argument <> "--to-comments" && argument <> "--from-comments")
        )
    with
    | Some conversion, Some Stdin ->
        match conversion (Console.In.ReadToEnd()) with
        | Ok converted ->
            printf "%s" converted
            0
        | Error errors ->
            eprintfn "%s" (errorText None errors)
            1
    | Some conversion, Some(Files(check, project, files)) when not files.IsEmpty || project.IsSome ->
        let paths =
            if files.IsEmpty then
                Project.checks (Path.GetFullPath project.Value)
                |> List.map (fun source -> Path.Combine(Path.GetFullPath project.Value, source.Path))
            else
                files |> List.map Path.GetFullPath
        try
            let prepared =
                paths
                |> List.map (fun path ->
                    let original = File.ReadAllText path
                    path, original, conversion original)
            let errors =
                prepared
                |> List.choose (fun (path, _, result) ->
                    match result with
                    | Error errors -> Some(errorText (Some path) errors)
                    | Ok _ -> None)
            if not errors.IsEmpty then
                eprintfn "%s" (String.concat "\n" errors)
                1
            else
                let mutable changed = false
                for path, original, result in prepared do
                    match result with
                    | Ok converted when original <> converted ->
                        changed <- true
                        if check then printfn "%s" path else File.WriteAllText(path, converted)
                    | _ -> ()
                if check && changed then 1 else 0
        with
        | :? IOException
        | :? UnauthorizedAccessException as error ->
            eprintfn "%s" error.Message
            1
    | _ -> problem usage

let run (arguments: string list) : int =
    match request arguments with
    | None -> problem usage
    | Some Stdin ->
        let text = Console.In.ReadToEnd()
        let outcome = formatText text
        printf "%s" outcome.Text
        match outcome.Problem with
        | Some problem ->
            eprintfn "%s" problem
            1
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
            | Error problem ->
                eprintfn "%s" problem
                1
            | Ok outcomes ->
                note outcomes
                writeProblems outcomes
                if check then
                    for outcome in outcomes do
                        if outcome.Changed then printfn "%s" outcome.Path
                let failed = outcomes |> List.exists _.Problem.IsSome
                let differs = outcomes |> List.exists _.Changed
                if failed || (check && differs) then 1 else 0
