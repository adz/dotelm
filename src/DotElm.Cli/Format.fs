/// Runs the pinned elm-format for one text, for several files, or for standard input. Everything
/// else in the tool asks for Elm in the one standard layout, and this is the only place that runs
/// the program.
module DotElm.Cli.Format

open System
open System.IO
open System.Text
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Compiler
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

// ---- Saying what the compiler says

type private Classification =
    | Foreign
    | CommentInExposing
    | ProofConditions of Module
    | ParseFailed of Error list
    | Ready of Module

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
        ProofConditions tree
    | Ok tree -> Ready tree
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
    let mutable prefix = "-- DOTELM_PROOF_"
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

let private wouldChange = "elm-format would change what it means; original left unchanged"

let private meansTheSame before tree after =
    match Parser.parseModule after with
    | Ok changed -> SyntaxMeaning.equivalent before tree after changed
    | Error _ -> false

/// Formats one text with elm-format --stdin. A text that cannot be formatted safely comes back
/// unchanged with the reason in Left, or the compiler's error in Problem.
let rec formatText (formatter: string option) (text: string) : Flow<Host, Never, TextOutcome> = flow {
    match classify text with
    | Foreign -> return { Text = text; Left = Some "foreign module"; Problem = None }
    | CommentInExposing -> return { Text = text; Left = Some "comment inside exposing (..)"; Problem = None }
    | ProofConditions tree ->
        let protectedText, restore = protectConditions text tree
        let! formatted = formatText formatter protectedText
        let unchanged reason = { Text = text; Left = Some reason; Problem = None }
        match formatted.Problem, restore formatted.Text with
        | Some problem, _ -> return unchanged problem
        | None, Error reason -> return unchanged reason
        | None, Ok restored ->
            if meansTheSame text tree restored then
                return { Text = restored; Left = None; Problem = None }
            else
                return unchanged wouldChange
    | ParseFailed errors -> return { Text = text; Left = None; Problem = Some(errorText None errors) }
    | Ready tree ->
        // elm-format 0.8.8 needs a second pass on a few old doc comments, so run until it is a
        // fixed point. Almost every file settles in one pass.
        let settled = { Text = text; Left = None; Problem = None }
        let rec settle remaining current =
            if remaining = 0 then
                Flow.succeed { settled with Text = current }
            else
                runElmFormat formatter current
                |> Flow.foldFlow
                    (fun output ->
                        if output = current then
                            Flow.succeed { settled with Text = current }
                        else
                            settle (remaining - 1) output)
                    (fun problem -> Flow.succeed { settled with Text = current; Problem = Some problem })
        let! formatted = settle 3 text
        // elm-format writes a number beyond an Int as another number.
        if formatted.Text = text || meansTheSame text tree formatted.Text then
            return formatted
        else
            return { settled with Left = Some wouldChange }
}

type FileOutcome = { Path: string; Changed: bool; Left: string option; Problem: string option }

/// Each file is replaced only after its complete formatting and safety check succeed.
let formatFiles
    (formatter: string option)
    (baseDir: string)
    (check: bool)
    (files: string list)
    : Flow<Host, Never, FileOutcome list> =
    let one path : Flow<Host, string, FileOutcome> = flow {
        let fullPath = Path.Combine(baseDir, path)
        let! text = FileSystem.readAllText fullPath |> Flow.mapError string
        let! outcome = formatText formatter text |> Flow.widenError
        let changed = text <> outcome.Text && outcome.Problem.IsNone && outcome.Left.IsNone
        if changed && not check then do! Replacing.text fullPath outcome.Text
        return {
            Path = path
            Changed = changed
            Left = outcome.Left
            Problem = outcome.Problem |> Option.map (fun problem -> path + ": " + problem)
        }
    }
    files
    |> Flow.traverse (fun path ->
        one path
        |> Flow.recover (fun problem ->
            Flow.succeed { Path = path; Changed = false; Left = None; Problem = Some problem }))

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
let private convertFiles conversion check project files : Flow<Host, string, string list> = flow {
    let! paths = pathsOf project files
    let! prepared =
        paths
        |> Flow.traverse (fun path ->
            FileSystem.readAllText path
            |> Flow.map (fun original -> path, original, conversion original)
            |> Flow.mapError string)
    let errors =
        prepared
        |> List.choose (fun (path, _, result) ->
            match result with
            | Error errors -> Some(errorText (Some path) errors)
            | Ok _ -> None)
    if not errors.IsEmpty then return! Error(String.concat "\n" errors)
    let changed =
        prepared
        |> List.choose (fun (path, original, result) ->
            match result with
            | Ok converted when original <> converted -> Some(path, converted)
            | _ -> None)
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
        match conversion (Host.live.Console.In.ReadToEnd()) with
        | Ok converted ->
            Say.text converted
            0
        | Error errors ->
            Say.asideLine (errorText None errors)
            1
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
