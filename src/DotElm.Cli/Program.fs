module DotElm.Cli.Program

open System
open System.IO
open System.Runtime.ExceptionServices
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.RegularExpressions
open System.Threading
open Axial
open Axial.FileSystem
open Axial.Network
open DotElm.Compiler
open DotElm.Programs
open DotElm.Compiler.Checking

let private usage =
    """Every command also uses the libraries that DIR/dotelm.json names, as in { "libraries": [ "../plant" ] }, and
builds the .NET code of each when it has changed. So --library and --assembly are only for others.

dotelm check --project DIR [--watch] [--all] [--library DIR]... [--assembly FILE]... [--libraries DIR]
    Says whether the program is right: its types, its rules and its tests in one answer, and then which changes to it no
    rule or test would notice. With --watch it answers again whenever a file is saved. Exits with 1 when something is
    wrong. A rule that is tested but not proved is told, and stops only a release. What was proved and tested before is
    remembered in DIR/obj, and changes are tried only in what is new; with --all they are tried in the whole program.
dotelm new DIR [--control]
    Starts a project in the new folder DIR: a small program that checks and runs, with a rule, a test and instructions
    for coding agents. With --control it is a control program with a pretend plant.
dotelm run --project DIR [--main Main.main] [--watch] [-- ARGUMENT...]
    Builds the program and runs it until it ends or is stopped, as by Ctrl+C. An unchanged program is not built again:
    it is kept in DIR/obj. With --watch it starts again from the beginning when its code changes; a version with errors
    is told, and the one before runs on.
dotelm build --project DIR --out FILE [--release] [--main Main.main] [--name NAME] [--format text|msbuild]
    [--library DIR]... [--assembly FILE]... [--libraries DIR] [--short-paths]
    Makes a .NET assembly: a program that runs the value after --main, or without it one that .NET code calls. A library is a folder
    with elm.json, and an assembly is the .NET code of one. Debuggers find the sources by their whole paths; with --short-paths the
    same sources give the same bytes in any folder. With --release every condition and check must be proved first
    (the full check); one that is not may be released only when release-exceptions.json lists it with a reason.
dotelm build --project DIR --pipe NAME [--main Main.main] [--name NAME] [--format text|json]
    Checks, builds and loads a development image in the running compiler. The last good version stays when a build fails.
dotelm mutate --project DIR [--count N] [--seed N] [--full] [--format text|json]
    [--library DIR]... [--libraries DIR]
    Changes the code and its conditions one small step at a time and proves each changed version. Says which
    changes were caught, which passed every condition (a condition is missing there), and any prover bug.
    Fails only on a prover bug.
dotelm test --project DIR [--test ID] [--seed N] [--count N] [--format text|json]
    Runs exposed Test.Test values under tests/ with the bundled upstream package in isolated, bounded workers.
dotelm approve --project DIR [--test ID]
    Runs the tests and writes what DotElm.Snapshot recorded to tests/snapshots/. Nothing else writes those files.
dotelm prove --project DIR [--full] [--format text|json] [--library DIR]... [--libraries DIR]
    [--review FILE [--since REF]] [--background --full]
    Checks type rules and exposed Bool properties. --review writes what changed in rules, conditions and checks since
    the git commit REF, or lists them all without --since. Exit 0: all proved; 1: refuted or unknown; 2: request error.
dotelm serve --project DIR --pipe NAME [--library DIR]... [--assembly FILE]... [--libraries DIR]
    Keeps a compiler running for the project, until it is stopped with Ctrl+C.
dotelm check --project DIR (--pipe NAME | --fresh) [--format text|json] [--library DIR]... [--libraries DIR]
    Only the types of DIR/src, with the running compiler or from nothing. Exits with 1 when the code has errors.
dotelm language-server [--project DIR] [--library DIR]... [--libraries DIR]
    Serves an editor over standard input and output. Without --project it finds the elm.json around what the editor opens.
dotelm mcp --project DIR [--library DIR]... [--assembly FILE]... [--libraries DIR]
    Serves the look, uses, run, check, prove, test, mutate and format tools as an MCP server over stdin and stdout.
dotelm inspect --project DIR [--format text|json] (look|uses|run|check|prove|test|mutate) [JSON-arguments]
    One inspect operation as a command. The JSON arguments are the same object the MCP tools take.
dotelm replay FILE --project DIR --logic Module.name
    Runs the logic over a control program's recording and says whether it decides the same.
dotelm bind LIST --library DIR [--check]
    Writes an Elm foreign module and the C# behind it for the .NET methods that the JSON file LIST names, in the library
    folder DIR. Every call is a Task Failure, a pure one a Result Failure. --check says whether the files are current.
dotelm effects --project DIR [--main Main.main] [--library DIR]... [--assembly FILE]... [--libraries DIR]
    [--format text|json]
    Lists what the program can do to the world outside, each with the .NET function and a place that uses it, and the
    services its host must give it. Without --main it covers everything the modules expose. It only informs.
dotelm format --project DIR [--check] [FILE ...]
    Formats src/, checks/ and tests/, or the given files, with the pinned elm-format.
dotelm format --stdin
    Formats standard input to standard output.
dotelm convert (--to-comments | --from-comments) (--project DIR | FILE ... | --stdin)
    Converts proof conditions to standard Elm comments, or restores checked syntax.
"""

type private Options = Map<string, string>
/// Stands between the values of an option that may be given several times.
let private between = '\n'

let private add name value (options: Options) =
    match Map.tryFind name options with
    | Some earlier -> options.Add(name, $"{earlier}{between}{value}")
    | None -> options.Add(name, value)

let private options (arguments: string list) : Options option =
    let rec read (found: Options) arguments =
        match arguments with
        | [] -> Some found
        | ("--fresh" | "--full" | "--background" | "--short-paths" as name) :: rest
        | ("--release" | "--watch" | "--all" as name) :: rest -> read (found.Add(name, "")) rest
        | ("--library" | "--assembly" as name) :: value :: rest -> read (add name value found) rest
        | ("--project" | "--out" | "--main" | "--name" | "--pipe" | "--libraries" | "--format" as name) :: value :: rest
        | ("--count" | "--seed" | "--test" | "--review" | "--since" as name) :: value :: rest ->
            read (found.Add(name, value)) rest
        | _ -> None
    read Map.empty arguments

let private several name (options: Options) =
    match Map.tryFind name options with
    | Some values -> List.ofArray (values.Split between)
    | None -> []

/// The options with the libraries of the project's dotelm.json, and the .NET code of each.
let private withLibraries (options: Options) : Result<Options, string> =
    match Map.tryFind "--project" options with
    | None -> Ok options
    | Some project ->
        flow {
            let! settings = Settings.read project
            let folders = settings.Libraries
            let! assemblies = folders |> Flow.traverse Libraries.assembly
            let options = folders |> List.fold (fun options folder -> add "--library" folder options) options
            return assemblies |> List.choose id |> List.fold (fun options path -> add "--assembly" path options) options
        }
        |> Host.run

let private catalog (options: Options) () =
    flow {
        let root = options |> Map.tryFind "--libraries" |> Option.defaultValue Project.libraries
        let! catalog = Catalogs.loadWith root (Libraries.builtIn @ several "--library" options)
        match Map.tryFind "--project" options with
        | Some project -> return! Catalogs.forProject project catalog
        | None -> return catalog
    }
    |> Host.run

let private verificationCatalog options () = catalog options () |> Result.bind Project.withTests

let private problem (message: string) =
    Say.asideLine (message.TrimEnd())
    2

/// Reads the application's sources, or reports the file that could not be read.
let private read (sources: Flow<Host.Host, FileSystemError, SourceFile list>) =
    match Host.run sources with
    | Ok sources -> sources
    | Error problem ->
        Say.asideLine (string problem)
        exit 2

/// The same sources, after telling what is no error but should be known.
let private noticed catalog (sources: SourceFile list) =
    for notice in Bootstrap.notices catalog sources do
        Say.asideLine notice
    sources

/// The whole path of a source, for a debugger.
let private place project path = Project.place project path |> Host.run |> Result.defaultValue path

/// Errors as MSBuild wants them, so that a build reports each at its place.
let private forMsBuild (project: string) (problems: string) =
    Regex.Replace(
        problems,
        @"^(\S+\.elm):(\d+):(\d+): (\w+): ",
        (fun found ->
            $"{Path.GetFullPath(found.Groups[1].Value, Path.GetFullPath project)}({found.Groups[2].Value},{found.Groups[3].Value}): error {found.Groups[4].Value}: "),
        RegexOptions.Multiline
    )

/// Writes a reply's errors in the form asked for. The running compiler sends the finished text too.
let private show format (reply: string) =
    use document = JsonDocument.Parse reply
    let root = document.RootElement
    match root.TryGetProperty "requestError" with
    | true, error -> problem $"""{error.GetProperty("code").GetString()}: {error.GetProperty("message").GetString()}"""
    | _ ->
        let diagnostics = root.GetProperty "diagnostics"
        if format = "json" then
            let notices =
                match root.TryGetProperty "notices" with
                | true, notices -> ",\"notices\":" + notices.GetRawText()
                | _ -> ""
            Say.text $"{{\"version\":1,\"diagnostics\":{diagnostics.GetRawText()}{notices}}}\n"
        else
            Say.text (root.GetProperty("text").GetString())
        if diagnostics.GetArrayLength() = 0 then 0 else 1

let private assemblies options =
    typeof<DotElm.Core.Order>.Assembly :: Libraries.builtInCode
    @ (several "--assembly" options
       |> List.map (Path.GetFullPath >> Reflection.Assembly.LoadFrom)
       |> List.filter (fun found ->
           not (List.contains found (typeof<DotElm.Core.Order>.Assembly :: Libraries.builtInCode))
           && found.IsDefined(typeof<DotElm.ElmPackageAttribute>, false)))

let private runInspect (surroundings: Surroundings) (arguments: string list) : int =
    let rec read (found: Options) arguments =
        match arguments with
        | ("--project" | "--format") as name :: value :: rest -> read (found.Add(name, value)) rest
        | ("--library" | "--assembly") as name :: value :: rest -> read (add name value found) rest
        | "--full" :: rest -> read (found.Add("--full", "")) rest
        | tool :: rest when not (tool.StartsWith("-", StringComparison.Ordinal)) -> Some(found, tool, rest)
        | _ -> None
    let one (options: Options) tool (argumentsJson: string) format =
        let options = options |> withLibraries |> Result.defaultWith (problem >> exit)
        match Inspect.start options["--project"] (assemblies options) (catalog options) surroundings with
        | Error problems -> problem (Diagnostics.text problems)
        | Ok state ->
            use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L, surroundings)
            let arguments =
                try
                    JsonNode.Parse argumentsJson
                with :? JsonException ->
                    JsonObject()
            match Inspect.Session(state, runner).Ask(tool, arguments) with
            | Inspect.Outcome.Bad message -> problem message
            | Inspect.Outcome.Good node ->
                Say.line (node.ToJsonString(if format = "json" then Json.serializer else Json.indented))
                0
    match read Map.empty arguments with
    | Some(options, tool, rest) when options.ContainsKey "--project" ->
        let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
        if format <> "text" && format <> "json" then
            problem usage
        else
            match rest with
            | [] -> one options tool "{}" format
            | [ argumentsJson ] -> one options tool argumentsJson format
            | _ -> problem usage
    | _ -> problem usage

let private showBuild format reply =
    use document = JsonDocument.Parse(reply: string)
    let root = document.RootElement
    match root.TryGetProperty "build" with
    | false, _ -> show format reply
    | true, built ->
        if format = "json" then
            Say.line reply
        else
            show "text" reply |> ignore
            for error in built.GetProperty("errors").EnumerateArray() do
                Say.line (error.GetString())
        if built.GetProperty("loaded").GetBoolean() then 0 else 1

/// `mutate`: exits 1 only when a prover bug was found, so that weak conditions never block anyone.
let private mutate (options: Options) (surroundings: Surroundings) =
    let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
    let whole name fallback =
        match Map.tryFind name options with
        | None -> Some fallback
        | Some value ->
            match Int32.TryParse value with
            | true, number -> Some number
            | _ -> None
    match whole "--count" MutationTesting.defaults.Count, whole "--seed" MutationTesting.defaults.Seed with
    | _ when format <> "text" && format <> "json" -> problem usage
    | None, _
    | _, None -> problem "--count and --seed take whole numbers."
    | Some count, Some seed ->
        let sources = read (Project.checks options["--project"])
        match verificationCatalog options () with
        | Error problems -> problem (Diagnostics.text problems)
        | Ok catalog ->
            let library = Generate.Library.load [ typeof<DotElm.Core.Order>.Assembly ]
            let tests =
                TestSuite.forMutation
                    options["--project"]
                    (TestAdapter.Adapter(catalog, [ typeof<DotElm.Core.Order>.Assembly ]))
                    sources
                    surroundings
            let settings = {
                MutationTesting.defaults with
                    Count = count
                    Seed = seed
                    Full = options.ContainsKey "--full"
            }
            match MutationTesting.run catalog library tests sources settings surroundings with
            | Error reason -> problem reason
            | Ok report ->
                Say.text (if format = "json" then MutationTesting.json report else MutationTesting.text report)
                if MutationTesting.hasBugs report then 1 else 0

let private test (options: Options) (surroundings: Surroundings) =
    let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
    let selection = Map.tryFind "--test" options
    let whole name fallback =
        match Map.tryFind name options with
        | None -> Some fallback
        | Some value ->
            match Int32.TryParse value with
            | true, number -> Some number
            | _ -> None
    let render report =
        Say.text (if format = "json" then Verification.json report else Verification.text report)
        Verification.exitCode report
    let invalid message = render (TestSuite.invalid Verification.defaults selection message)
    let allowed =
        Set.ofList [ "--project"; "--test"; "--seed"; "--count"; "--format"; "--library"; "--libraries"; "--assembly" ]
    if format <> "text" && format <> "json" then
        invalid "--format must be text or json."
    elif options.Keys |> Seq.exists (allowed.Contains >> not) then
        invalid "An option is not supported by test."
    else
        match whole "--seed" 0, whole "--count" 100 with
        | Some seed, Some count ->
            let settings = { Verification.defaults with Seed = seed; Count = count }
            match verificationCatalog options () with
            | Error problems -> invalid (Diagnostics.text problems)
            | Ok catalog ->
                TestSuite.run catalog (assemblies options) surroundings options["--project"] selection settings
                |> render
        | _ -> invalid "--seed and --count must be signed 32-bit integers."

/// The only command that writes snapshot files and approved recordings.
let private approve (options: Options) (surroundings: Surroundings) =
    match verificationCatalog options () with
    | Error problems -> problem (Diagnostics.text problems)
    | Ok catalog ->
        let project = options["--project"]
        let selection = Map.tryFind "--test" options
        let sources = read (Project.checks project)
        let assemblies = assemblies options
        let runsSnapshots =
            List.exists TestAdapter.isSuite sources
            && (match selection with
                | Some chosen -> not (Kept.matchesKept project chosen)
                | None -> true)
        let snapshots =
            if runsSnapshots then
                match TestSuite.approve catalog assemblies surroundings project selection with
                | Error reason -> Error reason
                | Ok result -> Ok result
            else
                Ok([], None)
        match snapshots with
        | Error reason -> problem ("A snapshot could not be written: " + reason)
        | Ok(writtenSnapshots, unfinishedSnapshots) ->
            match Kept.approve project catalog assemblies surroundings selection with
            | Error reason -> problem ("A recording could not be written: " + reason)
            | Ok(writtenRecordings, recordingFailures) ->
                for snapshot in writtenSnapshots do
                    let change = if snapshot.Approved.IsSome then "changed" else "added"
                    Say.line $"{change} {snapshot.Path}"
                for path in writtenRecordings do
                    Say.line $"changed {path}"
                let report =
                    match unfinishedSnapshots, recordingFailures with
                    | None, [] -> None
                    | Some report, [] -> Some report
                    | None, failures -> Some { TestSuite.nothing Verification.defaults with Results = failures }
                    | Some report, failures -> Some { report with Results = report.Results @ failures }
                match report with
                | Some report ->
                    Say.aside (Verification.text report)
                    Verification.exitCode report
                | None ->
                    if writtenSnapshots.IsEmpty && writtenRecordings.IsEmpty then
                        Say.line "Every snapshot already matches."
                    0

/// Writes an output file, making its folders first, as `elm make` and `dotnet build` do. Gives the exit code: `code`,
/// unless the file cannot be written.
let private writeMaking (path: string) (content: byte array) code =
    let written = flow {
        do! FileSystem.createDirectory (Path.GetDirectoryName(Path.GetFullPath path))
        do! FileSystem.writeAllBytes path content
    }
    match Host.run written with
    | Ok() -> code
    | Error reason -> problem $"{path} could not be written: {reason}"

/// `build --release` first runs the full check: it goes on only when every condition and check is proved or is an
/// approved exception, and names each approved one. Anything that blocks is printed with what to do about it.
/// The "before" side of a review: the project's rules, conditions and checks as they were at the git commit given by
/// --since, reviewed from its files at that commit; without --since, nothing, so every rule is listed as new.
let private reviewBefore (options: Options) catalog surroundings : Result<RulesReview.Entry array * string, string> =
    match Map.tryFind "--since" options with
    | None -> Ok([||], "every rule, as no --since commit was given")
    | Some reference ->
        let project = options["--project"]
        let git arguments =
            Tools.run "git" arguments project ""
            |> Host.run
            |> Result.mapError (function
                | Tools.Problem.NotStarted reason -> "git could not be started: " + reason
                | Tools.Problem.Refused reason
                | Tools.Problem.Interrupted reason -> reason)
        let folder = Files.now (Files.newFolder "dotelm-review-")
        try
            git [ "rev-parse"; "--show-prefix" ]
            |> Result.bind (fun prefix ->
                git [ "archive"; "--format=tar"; reference + ":" + Text.Encoding.UTF8.GetString(prefix).Trim() ])
            |> Result.mapError (fun reason ->
                $"--since {reference}: git cannot give the project at that commit: {reason}")
            |> Result.bind (fun archive ->
                Formats.Tar.TarFile.ExtractToDirectory(new MemoryStream(archive), folder, false)
                let earlier = read (Project.checks folder)
                match
                    Build.review
                        catalog
                        [ typeof<DotElm.Core.Order>.Assembly ]
                        surroundings
                        false
                        false
                        [||]
                        ""
                        earlier
                with
                | Error problems ->
                    Error(
                        $"--since {reference}: the project at that commit does not check:\n"
                        + Diagnostics.text problems
                    )
                | Ok(_, _, snapshot) -> RulesReview.parseSnapshot snapshot)
            |> Result.map (fun before -> before, $"changes since {reference}")
        finally
            Files.now (FileSystem.deleteDirectory folder true)

/// The project's tests, when it has any: a release needs every one of them to run and pass.
let private releaseTests (options: Options) catalog sources surroundings =
    if not (List.exists TestAdapter.isSuite sources) then
        true
    else
        let report =
            TestSuite.run catalog (assemblies options) surroundings options["--project"] None Verification.defaults
        Say.aside (Verification.text report)
        let accepted = Verification.releaseDecision report
        if not accepted then Say.asideLine "Release blocked: a test did not pass."
        accepted

let private releaseGate (options: Options) catalog surroundings =
    let sources = read (Project.checks options["--project"])
    match ReleaseGate.read options["--project"] |> Host.run with
    | Error reason ->
        Say.asideLine reason
        false
    | Ok exceptions ->
        match
            Project.withTests catalog
            |> Result.bind (fun catalog ->
                Build.properties catalog (assemblies options) surroundings false sources
                |> Result.map (fun report -> report, catalog))
        with
        | Error problems ->
            Say.aside (Diagnostics.text problems)
            false
        | Ok(report, catalog) ->
            Say.asideLine (ReleaseGate.evidence report)
            match ReleaseGate.judge report.Answers exceptions with
            | Ok approved ->
                for line in approved do
                    Say.asideLine line
                releaseTests options catalog sources surroundings
            | Error blocking ->
                Say.asideLine "Release blocked:"
                for line in blocking do
                    Say.asideLine $"  {line}"
                false

let private purpose (options: Options) =
    match Map.tryFind "--main" options with
    | Some main -> Build.Purpose.Run main
    | None -> Build.Purpose.Call

/// `effects`: what the program can get to outside itself, whether or not a run goes that far.
let private effects (options: Options) =
    let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
    if format <> "text" && format <> "json" then
        problem usage
    else
        match catalog options () with
        | Error problems -> problem (Diagnostics.text problems)
        | Ok catalog ->
            let sources = read (Project.sources options["--project"]) |> noticed catalog
            match Build.effects catalog (assemblies options) sources (purpose options) with
            | Error problems ->
                Say.text problems
                1
            | Ok found when format = "json" ->
                let items = JsonArray()
                for effect in found do
                    let item = JsonObject()
                    item["kind"] <- (if effect.IsService then "service" else "effect")
                    item["name"] <- effect.Name
                    item["function"] <- effect.Function
                    item["path"] <- effect.Path
                    item["line"] <- effect.Range.Start.Line
                    item["owner"] <- effect.Owner
                    items.Add item
                Say.line (items.ToJsonString())
                0
            | Ok found ->
                if found.IsEmpty then Say.line "No effects."
                for effect in found do
                    let kind = if effect.IsService then "service " else ""
                    let place = $"{effect.Path}:{effect.Range.Start.Line}"
                    Say.line $"{kind}{effect.Name}: {effect.Function}, used by {effect.Owner} at {place}"
                0

let private originOf (options: Options) main : KeptProgram.Origin = {
    Project = options["--project"]
    Main = main
    Root = options |> Map.tryFind "--libraries" |> Option.defaultValue Project.libraries
    Libraries = several "--library" options
    Assemblies = several "--assembly" options
}

/// Where this project's checks are remembered, unless something that they depend on cannot be read.
let private memoryOf (options: Options) : Remembered.Place option =
    let origin = originOf options ""
    KeptProgram.key origin []
    |> Host.run
    |> Result.toOption
    |> Option.map (fun key -> { Path = KeptProgram.fileOf origin "checked"; Key = key })

/// The last good answer of `check` in words, which is given again while nothing that it depends on changed.
type private LastAnswer(options: Options, sources: SourceFile list) =
    // Beside the programs that `run` keeps, which have the names of modules.
    let origin = originOf options "check"
    let key () =
        // Recordings can hold more than the sources say, and what they need is read when they are tried.
        let recordings = Path.Combine(options["--project"], "tests", "recordings")
        if FileSystem.directoryExists recordings |> Host.run <> Ok false then
            None
        else
            KeptProgram.key origin sources |> Host.run |> Result.toOption
    let before = key ()

    member _.Find() =
        before
        |> Option.bind (fun key -> KeptProgram.find origin key |> Host.get)
        |> Option.map (fun kept -> kept.Notices, Text.Encoding.UTF8.GetString kept.Image)

    /// Keeps it, unless something changed while it was found.
    member _.Keep(notices: string list, words: string) =
        match before with
        | Some made when key () = before ->
            KeptProgram.keep origin made { Notices = notices; Image = Text.Encoding.UTF8.GetBytes words } |> Host.get
        | _ -> ()

/// Checks the program once, and then looks for rules that are missing.
let private checkOnce (checker: Everything.Checker) (sources: SourceFile list) everywhere (keep: string -> unit) =
    let answer = checker.Check sources
    let words = Everything.text answer
    Say.text words
    let code = Everything.exitCode answer
    if code <> 0 || not answer.Says then
        code
    else
        if not Host.live.Console.IsOutputRedirected then
            Say.line "Now changing it in small ways, to find rules that are missing..."
        match checker.Gaps(sources, Everything.changes, everywhere, (fun () -> true)) with
        | Ok gaps ->
            if gaps.IsEmpty && not Host.live.Console.IsOutputRedirected then Say.line "None found."
            Say.text (Everything.gapsText gaps)
            keep (words + Everything.gapsText gaps)
            0
        | Error reason -> problem reason

let private checkEverything (options: Options) (surroundings: Surroundings) =
    let project = options["--project"]
    let sources = read (Project.checks project)
    if sources.IsEmpty then
        problem $"""There are no Elm files under {Path.Combine(project, "src")}."""
    elif sources |> List.countBy _.Id |> List.exists (fun (_, count) -> count > 1) then
        problem "Module names must be unique across src/, checks/ and tests/. Rename a duplicate module."
    else
        let everywhere, watches = options.ContainsKey "--all", options.ContainsKey "--watch"
        let last = LastAnswer(options, sources)
        match (if everywhere || watches then None else last.Find()) with
        | Some(notices, words) ->
            List.iter Say.asideLine notices
            Say.text words
            0
        | None ->
            match verificationCatalog options () with
            | Error problems -> problem (Diagnostics.text problems)
            | Ok catalog ->
                noticed catalog sources |> ignore
                let assemblies = assemblies options
                let recordings = Kept.Checker(project, catalog, assemblies, surroundings)
                let checker =
                    Everything.Checker(
                        project,
                        catalog,
                        assemblies,
                        surroundings,
                        recordings = recordings.Check,
                        ?memory = memoryOf options
                    )
                if watches then
                    use stop = new DotElm.StopSignals()
                    Everything.watch checker everywhere ((Project.checksReader project).Poll Say.aside) Say.text
                    |> _.RunSynchronously(Host.live, stop.Token)
                    |> ignore
                    0
                else
                    let notices = Bootstrap.notices catalog sources |> List.ofSeq
                    checkOnce checker sources everywhere (fun words -> last.Keep(notices, words))

/// The services of this machine and those that libraries add.
let private servicesOf (assemblies: Reflection.Assembly list) =
    (DotElm.Services.None.With<DotElm.Core.IClock>(DotElm.Core.SystemClock()), assemblies)
    ||> List.fold (fun services assembly ->
        (services, assembly.GetExportedTypes() |> Array.collect _.GetMethods())
        ||> Array.fold (fun services method ->
            if method.IsDefined(typeof<DotElm.AddsServicesAttribute>, false) then
                method.Invoke(null, [| services |]) :?> DotElm.Services
            else
                services))

/// Where a program finds its settings: in settings.json in the folder of the project, and in the environment.
let private settingsOf (options: Options) (surroundings: Surroundings) =
    { new DotElm.Start.ISettings with
        member _.Given() =
            let file = Path.Combine(options["--project"], "settings.json")
            let text =
                flow {
                    let! isThere = FileSystem.fileExists file
                    if isThere then return! FileSystem.readAllText file |> Flow.map Some else return None
                }
                |> Host.run
            {
                File = file
                Text = text |> Result.defaultWith (string >> failwith)
                Variables = surroundings.ForSettings
            }
    }

/// Runs a program until it ends or is stopped, and gives its exit code.
let private runImage (image: byte array) (services: DotElm.Services) =
    use stop = new DotElm.StopSignals()
    let program =
        Flow.fromTask (fun token -> DotElm.Host.Run(DotElm.Host.Load(new MemoryStream(image)), services, token))
    match program.RunSynchronously((), stop.Token) with
    | Exit.Success code -> code
    | Exit.Failure Cause.Interrupt when stop.Token.IsCancellationRequested -> stop.Code
    | Exit.Failure(Cause.Die error) ->
        ExceptionDispatchInfo.Throw error
        1
    | Exit.Failure cause -> failwith (Cause.prettyPrint Never.absurd cause)

let private runMain (options: Options) = options |> Map.tryFind "--main" |> Option.defaultValue "Main.main"

let private buildToRun (options: Options) catalog assemblies sources =
    Build.programAt
        (place options["--project"])
        "Program"
        catalog
        assemblies
        sources
        (Build.Purpose.Run(runMain options))

/// The project's program: the kept one when nothing has changed, and otherwise a new one, which is kept.
let private programToRun (options: Options) assemblies : Result<KeptProgram.Program, int> =
    let origin = originOf options (runMain options)
    let sources = read (Project.sources options["--project"])
    // Without one, because a file cannot be read, making the program says which.
    let key () = KeptProgram.key origin sources |> Host.run |> Result.toOption
    let before = key ()
    match before |> Option.bind (fun key -> KeptProgram.find origin key |> Host.get) with
    | Some program -> Ok program
    | None ->
        match catalog options () with
        | Error problems -> Error(problem (Diagnostics.text problems))
        | Ok catalog ->
            let notices = Bootstrap.notices catalog sources |> List.ofSeq
            match buildToRun options catalog assemblies sources with
            | Error problems ->
                List.iter Say.asideLine notices
                Say.text problems
                Error 1
            | Ok image ->
                let program: KeptProgram.Program = { Notices = notices; Image = image }
                // A library may have changed while the compiler was reading.
                match before with
                | Some made when key () = before -> KeptProgram.keep origin made program |> Host.get
                | _ -> ()
                Ok program

/// `run`: the program, once or again whenever its code changes.
let private run (options: Options) (surroundings: Surroundings) =
    let assemblies = assemblies options
    let services () = (servicesOf assemblies).With<DotElm.Start.ISettings>(settingsOf options surroundings)
    if options.ContainsKey "--watch" then
        match catalog options () with
        | Error problems -> problem (Diagnostics.text problems)
        | Ok catalog ->
            use stop = new DotElm.StopSignals()
            let files = Project.sourcesReader options["--project"]
            let build = buildToRun options catalog assemblies
            RunAgain.watch services (files.Poll Say.aside) build Say.aside
            |> _.RunSynchronously(Host.live, stop.Token)
            |> ignore
            stop.Code
    else
        match programToRun options assemblies with
        | Error code -> code
        | Ok program ->
            List.iter Say.asideLine program.Notices
            runImage program.Image (services ())

/// `serve`: keeps the compiler for one project until Ctrl+C.
let private serve (options: Options) =
    match Protocol.startWith options["--project"] (assemblies options) (catalog options) with
    | Error problems -> problem (Diagnostics.text problems)
    | Ok state ->
        use stop = new DotElm.StopSignals()
        Service.serve options["--pipe"] state (fun () -> Say.line "ready")
        |> _.RunSynchronously(Host.live, stop.Token)
        |> function
            | Exit.Failure(Cause.Fail reason) -> problem (reason.ToString())
            | _ -> 0

/// Asks the compiler that runs on the pipe, if there is one.
let private askRunning (options: Options) question (show: string -> int) =
    match Service.connected options["--pipe"] question |> Host.run with
    | Ok reply -> show reply
    | Error(NetworkError.ConnectFailed _) ->
        problem $"""No compiler is running on the pipe "{options["--pipe"]}". Start one with dotelm serve."""
    | Error lost -> problem (lost.ToString())

let private serveEditor (options: Options) (surroundings: Surroundings) =
    let libraries = options |> Map.tryFind "--libraries" |> Option.defaultValue Project.libraries
    use input = Host.live.Console.OpenStandardInput()
    use output = Host.live.Console.OpenStandardOutput()
    // Only the Elm of a library matters while typing, so its .NET code is not built.
    let forProject folder =
        Settings.read folder
        |> Host.run
        |> Result.bind (fun settings ->
            catalog (settings.Libraries |> List.fold (fun options folder -> add "--library" folder options) options) ()
            |> Result.mapError Diagnostics.text)
    LanguageServer.run input output (Map.tryFind "--project" options) libraries surroundings.Formatter forProject

let private serveAgent (options: Options) (surroundings: Surroundings) =
    match Inspect.start options["--project"] (assemblies options) (catalog options) surroundings with
    | Error problems -> problem (Diagnostics.text problems)
    | Ok state ->
        use input = Host.live.Console.OpenStandardInput()
        use output = Host.live.Console.OpenStandardOutput()
        use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L, surroundings)
        Mcp.run input output (Inspect.Session(state, runner))

[<EntryPoint>]
let main arguments =
    let surroundings, variables = Host.readSurroundings ()
    match List.ofArray arguments with
    | ("serve" | "language-server" | "mcp") :: _ -> Collector.ensure variables
    | _ -> ()
    match List.ofArray arguments with
    | [ "--internal-check-replay"; image; home; methodName ] ->
        ChecksReplay.worker Host.live.Console image home methodName
    | [ "--internal-value-replay"; image; evaluation; memory; output; fuzz; shrink ] ->
        TestWorker.serve Host.live.Console image {
            EvaluationMilliseconds = Int32.Parse evaluation
            MemoryBytes = Int64.Parse memory
            OutputBytes = Int32.Parse output
            FuzzMilliseconds = Int32.Parse fuzz
            ShrinkMilliseconds = Int32.Parse shrink
        }
    | "new" :: rest -> NewProject.run rest
    | "inspect" :: rest -> runInspect surroundings rest
    | "replay" :: rest -> Replay.run Host.live.Console surroundings rest
    | "format" :: rest -> Format.run surroundings.Formatter rest
    | "convert" :: rest -> Format.convert rest
    | "bind" :: rest -> Bind.run rest
    | command :: rest ->
        let rest =
            match command, List.tryFindIndex ((=) "--") rest with
            | "run", Some index ->
                DotElm.Terminal.ThisTerminal.Arguments <- Array.ofList (List.skip (index + 1) rest)
                List.take index rest
            | _ -> rest
        let options =
            match options rest |> Option.map (if command = "language-server" then Ok else withLibraries) with
            | Some(Ok options) -> Some options
            | Some(Error reason) -> exit (problem reason)
            | None -> None
        match command, options with
        | "run", Some options when options.ContainsKey "--project" -> run options surroundings
        | "serve", Some options when options.ContainsKey "--project" && options.ContainsKey "--pipe" -> serve options
        | "language-server", Some options -> serveEditor options surroundings
        | "mcp", Some options when options.ContainsKey "--project" -> serveAgent options surroundings
        | "inspect-evaluate", Some _ ->
            Evaluate.serve (Host.live.Console.OpenStandardInput()) (Host.live.Console.OpenStandardOutput())
        | "build", Some options when
            options.ContainsKey "--project" && options.ContainsKey "--pipe" && not (options.ContainsKey "--out")
            ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            if format <> "text" && format <> "json" then
                problem usage
            else
                let name = options |> Map.tryFind "--name" |> Option.defaultValue "Program"
                let question = Service.buildProject options["--project"] name (Map.tryFind "--main" options)
                askRunning options question (showBuild format)
        | "build", Some options when
            options.ContainsKey "--project" && options.ContainsKey "--out" && not (options.ContainsKey "--pipe")
            ->
            match catalog options () with
            | Error problems -> problem (Diagnostics.text problems)
            | Ok catalog when options.ContainsKey "--release" && not (releaseGate options catalog surroundings) -> 1
            | Ok catalog ->
                let place = if options.ContainsKey "--short-paths" then id else place options["--project"]
                match
                    Build.programAt
                        place
                        (options |> Map.tryFind "--name" |> Option.defaultValue "Program")
                        catalog
                        (assemblies options)
                        (read (Project.sources options["--project"]) |> noticed catalog)
                        (purpose options)
                with
                | Ok image -> writeMaking options["--out"] image 0
                | Error problems ->
                    Say.text (
                        if Map.tryFind "--format" options = Some "msbuild" then
                            forMsBuild options["--project"] problems
                        else
                            problems
                    )
                    1
        | "effects", Some options when options.ContainsKey "--project" -> effects options
        | "prove", Some options when options.ContainsKey "--project" ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            let sources = read (Project.checks options["--project"])
            if format <> "text" && format <> "json" then
                problem usage
            elif options.ContainsKey "--background" && not (options.ContainsKey "--full") then
                problem "Background analysis requires --full; it never delays a quick answer."
            elif sources |> List.groupBy _.Id |> List.exists (fun (_, files) -> files.Length > 1) then
                problem "Module names must be unique across src/, checks/ and tests/. Rename a duplicate module."
            else
                let reviewing = options.ContainsKey "--review" || options.ContainsKey "--background"
                match verificationCatalog options () with
                | Error problems -> problem (Diagnostics.text problems)
                | Ok catalog ->
                    match if reviewing then reviewBefore options catalog surroundings else Ok([||], "") with
                    | Error reason -> problem reason
                    | Ok(before, title) ->
                        let checkedRules =
                            if reviewing then
                                Build.review
                                    catalog
                                    [ typeof<DotElm.Core.Order>.Assembly ]
                                    surroundings
                                    (not (options.ContainsKey "--full"))
                                    (options.ContainsKey "--background")
                                    before
                                    title
                                    sources
                                |> Result.map (fun (report, review, _) -> report, Some review)
                            else
                                Build.properties
                                    catalog
                                    [ typeof<DotElm.Core.Order>.Assembly ]
                                    surroundings
                                    (not (options.ContainsKey "--full"))
                                    sources
                                |> Result.map (fun report -> report, None)
                        match checkedRules with
                        | Error problems ->
                            Say.text (
                                if format = "json" then
                                    Diagnostics.json (Diagnostics.lineAt sources) problems
                                else
                                    Diagnostics.text problems
                            )
                            1
                        | Ok(report, _) when report.Answers.IsEmpty ->
                            problem (
                                "No exposed Bool properties were found under checks/ or tests/. "
                                + "Add a concrete Bool-returning property."
                            )
                        | Ok(report, review) ->
                            Say.text (
                                if format = "json" then
                                    Checks.json (Diagnostics.lineAt sources) report
                                else
                                    Checks.text report
                            )
                            let proved = report.Answers |> List.forall (fun it -> it.Verdict = Checks.Verdict.Proved)
                            let code = if proved then 0 else 1
                            match Map.tryFind "--review" options, review with
                            | Some path, Some review ->
                                writeMaking path (Text.Encoding.UTF8.GetBytes(review: string)) code
                            | _ -> code
        | "mutate", Some options when options.ContainsKey "--project" -> mutate options surroundings
        | "approve", Some options when options.ContainsKey "--project" -> approve options surroundings
        | "test", Some options when options.ContainsKey "--project" -> test options surroundings
        | "check", Some options when
            options.ContainsKey "--project"
            && not (options.ContainsKey "--pipe" || options.ContainsKey "--fresh" || options.ContainsKey "--format")
            ->
            checkEverything options surroundings
        | "check", Some options when
            options.ContainsKey "--project" && options.ContainsKey "--pipe" <> options.ContainsKey "--fresh"
            ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            if format <> "text" && format <> "json" then
                problem usage
            elif options.ContainsKey "--fresh" then
                let sources = read (Project.sources options["--project"])
                if sources.IsEmpty then
                    problem $"""There are no Elm files under {Path.Combine(options["--project"], "src")}."""
                else
                    match catalog options () with
                    | Error problems -> problem (Diagnostics.text problems)
                    | Ok catalog ->
                        let reply = Session.check (noticed catalog sources) catalog
                        Say.text (
                            if format = "json" then
                                Diagnostics.json (Diagnostics.lineAt sources) reply.Diagnostics
                            else
                                Diagnostics.text reply.Diagnostics
                        )
                        if reply.Diagnostics.IsEmpty then 0 else 1
            else
                askRunning options (Service.checkProject options["--project"]) (show format)
        | _ -> problem usage
    | [] -> problem usage
