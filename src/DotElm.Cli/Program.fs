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
        | ("--release" | "--watch" | "--all" | "--alone" | "--stay" as name) :: rest -> read (found.Add(name, "")) rest
        | ("--library" | "--assembly" as name) :: value :: rest -> read (add name value found) rest
        | ("--project" | "--out" | "--main" | "--name" | "--target" | "--pipe" as name) :: value :: rest
        | ("--libraries" | "--format" | "--count" | "--seed" | "--test" as name) :: value :: rest
        | ("--review" | "--since" as name) :: value :: rest -> read (found.Add(name, value)) rest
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
    let loading = flow {
        let root = options |> Map.tryFind "--libraries" |> Option.defaultValue Project.libraries
        let! catalog = Catalogs.loadWith root (Libraries.builtIn @ several "--library" options)
        match Map.tryFind "--project" options with
        | Some project -> return! Catalogs.forProject project catalog
        | None -> return catalog
    }
    Timing.step "loading the libraries" (fun () -> Host.run loading)

let private verificationCatalog options () =
    let withTests catalog = Timing.step "the packages for tests" (fun () -> Project.withTests catalog)
    catalog options () |> Result.bind withTests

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
            problem (Usage.about "inspect")
        else
            match rest with
            | [] -> one options tool "{}" format
            | [ argumentsJson ] -> one options tool argumentsJson format
            | _ -> problem (Usage.about "inspect")
    | _ -> problem (Usage.about "inspect")

/// The pages of the libraries, and of a project's own modules when there is a project.
let private docPages (options: Options) : Result<Docs.Page list, string> =
    let own =
        match Map.tryFind "--project" options with
        | None -> []
        | Some project ->
            read (Project.sources project)
            |> List.choose (fun source ->
                (Parser.parsePartial source.Text).Tree |> Option.map (fun tree -> Docs.page source.Text tree))
    catalog (options.Remove "--project") ()
    |> Result.mapError Diagnostics.text
    |> Result.map (fun catalog ->
        own
        @ [
            for source, tree in Bootstrap.offeredSources catalog ->
                { Docs.page source.Text tree with Package = Bootstrap.withoutVersion source.Id.Package }
        ]
        |> List.sortBy _.Module)

/// Writes the pages in a folder.
let private writeDocs (folder: string) pages =
    let written = flow {
        do! FileSystem.createDirectory folder
        do! FileSystem.writeAllText (Path.Combine(folder, "README.md")) (Docs.contentsPage pages)
        for page: Docs.Page in pages do
            do! FileSystem.writeAllText (Path.Combine(folder, page.Module + ".md")) (Docs.markdown page)
    }
    match Host.run written with
    | Ok() -> 0
    | Error reason -> problem $"{folder} could not be written: {reason}"

/// `docs`: what there is to use, a module or a name of one, or all of it as pages.
let private docs (arguments: string list) =
    let rec split (found: Options) names arguments =
        match arguments with
        | ("--project" | "--search" | "--out" | "--libraries") as name :: value :: rest ->
            split (found.Add(name, value)) names rest
        | "--library" :: value :: rest -> split (add "--library" value found) names rest
        | name :: rest when not (name.StartsWith("--", StringComparison.Ordinal)) -> split found (name :: names) rest
        | [] when names.Length < 2 -> Some(found, List.tryHead names)
        | _ -> None
    let here (options: Options) =
        if
            not (options.ContainsKey "--project")
            && (FileSystem.fileExists "elm.json" |> Host.run |> Result.defaultValue false)
        then
            options.Add("--project", ".")
        else
            options
    match split Map.empty [] arguments with
    | None -> problem (Usage.about "docs")
    | Some(options, name) ->
        match here options |> withLibraries |> Result.bind (fun options -> docPages options) with
        | Error reason -> problem reason
        | Ok pages ->
            let say lines =
                lines |> List.iter Say.line
                0
            match name, Map.tryFind "--search" options, Map.tryFind "--out" options with
            | _, _, Some folder -> writeDocs folder pages
            | _, Some words, _ -> say (Docs.search pages words)
            | None, _, _ -> say (Docs.index pages)
            | Some name, _, _ ->
                match Docs.ask pages name with
                | Ok lines -> say lines
                | Error reason ->
                    Say.asideLine reason
                    1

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

/// What the compiler in Elm has to know of a project, unless the one in F# has to do the work.
let private forElm (options: Options) (sources: SourceFile list) : Native.Own option =
    let known = flow {
        let! settings = Settings.read options["--project"]
        let! listed = Catalogs.listed options["--project"] settings.Libraries
        return settings, listed
    }
    match Host.run known with
    // The compiler in Elm only knows the packages that come with the tool.
    | Ok(settings, listed) when not (options.ContainsKey "--libraries" || List.isEmpty sources) ->
        Some {
            RepeatedImports = settings.RepeatedImports
            Folders = several "--library" options
            Code = assemblies options |> List.except (typeof<DotElm.Core.Order>.Assembly :: Libraries.builtInCode)
            Listed = listed
        }
    | _ -> None

/// The errors in this part of a project, with what is only good to know, if the compiler in Elm finds any. The one in
/// F# takes several times as long.
let private errorsInElm options part (sources: SourceFile list) : (string list * Diagnostic list) option =
    forElm options sources
    |> Option.bind (fun library ->
        match Told.errors options["--project"] library part with
        | None
        | Some [] -> None
        | Some errors -> Some(Bootstrap.noticesUnder library.RepeatedImports sources, errors))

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
    | _ when format <> "text" && format <> "json" -> problem (Usage.about "mutate")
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
            let project, assemblies = options["--project"], assemblies options
            match forElm options (read (Project.checks project)) with
            | Some library ->
                let prepare sources =
                    match errorsInElm options Project.Part.Everything sources with
                    | Some(_, errors) -> Error errors
                    | None ->
                        verificationCatalog options ()
                        |> Result.bind (fun catalog -> TestAdapter.prepare catalog assemblies sources)
                TestSuite.runQuick library assemblies prepare project surroundings selection settings |> render
            | None ->
                match verificationCatalog options () with
                | Error problems -> invalid (Diagnostics.text problems)
                | Ok catalog -> TestSuite.run catalog assemblies surroundings project selection settings |> render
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

/// `build --target native`.
let private buildNative (options: Options) catalog =
    let main = options |> Map.tryFind "--main" |> Option.defaultValue "Main.main"
    let sources = read (Project.sources options["--project"]) |> noticed catalog
    match Build.checkCommand catalog sources main with
    | Error problems ->
        Say.text problems
        1
    | Ok() ->
        if Native.isFirst () then
            Say.asideLine "The first native program takes a minute or two: the compiler for it is made first."
        let libraries = Libraries.builtIn @ several "--library" options
        match Native.build options["--project"] libraries main options["--out"] |> Host.run with
        | Ok() -> 0
        | Error reason ->
            Say.asideLine (reason.TrimEnd())
            1

/// `effects`: what the program can get to outside itself, whether or not a run goes that far.
let private effects (options: Options) =
    let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
    if format <> "text" && format <> "json" then
        problem (Usage.about "effects")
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
    |> Option.map (fun key -> { Project = options["--project"]; Path = KeptProgram.fileOf origin "checked"; Key = key })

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

/// One check: its answer, and then the rules that are missing.
let private checkOnce catalog (checker: Everything.Checker) (sources: SourceFile list) everywhere : Resident.Check =
    let notices = Bootstrap.notices catalog sources |> Seq.map Resident.Aside |> List.ofSeq
    let first () =
        let answer = checker.Check sources
        let code = Everything.exitCode answer
        let isRight = code = 0 && answer.Says
        notices @ Resident.Text(Everything.text answer) :: (if isRight then [] else [ Resident.Code code ])
    let more go =
        match checker.Gaps(sources, Everything.changes, everywhere, go) with
        | Ok gaps when go () -> Some [ Resident.Text(Everything.gapsText gaps); Resident.Code 0 ]
        | Ok _ -> None
        | Error reason -> Some [ Resident.Aside reason; Resident.Code 2 ]
    { First = first; More = more; Found = fun () -> None }

/// Prints what a check says. `keep` is given the notices and the words of a good one.
let private tell (keep: string list * string -> unit) =
    let notices, words = ResizeArray<string>(), Text.StringBuilder()
    let say said =
        match said with
        | Resident.Text part ->
            words.Append part |> ignore
            Say.text part
        | Resident.Aside part ->
            notices.Add(part.TrimEnd())
            Say.asideLine (part.TrimEnd())
        | Resident.Code 0 -> keep (List.ofSeq notices, words.ToString())
        | Resident.Later -> Say.line "Now looking for rules that are missing. Check again to see what was found."
        | Resident.Code _ -> ()
    say

let private makeChecker (options: Options) (surroundings: Surroundings) catalog =
    let project, assemblies = options["--project"], assemblies options
    let recordings = Kept.Checker(project, catalog, assemblies, surroundings)
    Everything.Checker(
        project,
        catalog,
        assemblies,
        surroundings,
        recordings = recordings.Check,
        ?memory = memoryOf options
    )

let private watchEverything (checker: Everything.Checker) project everywhere =
    use stop = new DotElm.StopSignals()
    Everything.watch checker everywhere ((Project.checksReader project).Poll Say.aside) Say.text
    |> _.RunSynchronously(Host.live, stop.Token)
    |> ignore
    0

/// Answers for as long as someone asks. Its files are read again for each question.
let private stay (options: Options) catalog (checker: Everything.Checker) (place: Remembered.Place) =
    let project = options["--project"]
    let reader = Project.checksReader project
    let read () = reader.Read() |> Host.run
    /// The last program that was searched to the end, and what that gave.
    let mutable searched: (SourceFile list * Resident.Said list) option = None
    let check everywhere : Resident.Check * (unit -> bool) =
        match read () with
        | Ok sources ->
            let check = checkOnce catalog checker sources everywhere
            let more go =
                let found = check.More go
                found |> Option.iter (fun found -> searched <- Some(sources, found))
                found
            let before () = searched |> Option.filter (fst >> (=) sources) |> Option.map snd
            { check with More = more; Found = before }, (fun () -> read () = Ok sources)
        | Error unread ->
            let unread = [ Resident.Aside(string unread); Resident.Code 2 ]
            { First = (fun () -> unread); More = (fun _ -> None); Found = fun () -> None }, (fun () -> false)
    use stop = new DotElm.StopSignals()
    Resident.stay project (Resident.nameOf place.Key) check |> _.RunSynchronously(Host.live, stop.Token) |> ignore
    0

/// The errors in a project with its checks and tests, and the libraries. Those are only needed when there is no
/// mistake, but most programs have none, and loading them takes time.
let private mistakesAndCatalog options sources =
    flow {
        let! looking = Flow.sync (fun () -> errorsInElm options Project.Part.Everything sources) |> Flow.fork
        let! catalog = Flow.sync (verificationCatalog options)
        let! found = Fiber.join looking
        return found, catalog
    }
    |> Flow.scoped
    |> Host.get

/// The answer for a project without recordings, which the compiler in Elm gives in much less time. Nothing for another
/// project, or when that compiler cannot be asked.
let private fromElm options surroundings (sources: SourceFile list) : (string list * Everything.Answer) option =
    let project: string = Map.find "--project" options
    let assemblies = assemblies options
    // Whether there are rules, only the compiler knows. With these it does not have to be asked.
    let hasRules (source: SourceFile) =
        source.Path.StartsWith("checks/", StringComparison.Ordinal)
        || Regex.IsMatch(source.Text, @"^\s*(requires|ensures|invariant)\b", RegexOptions.Multiline)
    let hasTests, hasRules = List.exists TestAdapter.isSuite sources, List.exists hasRules sources
    let tests library unlessRules =
        Timing.step "the tests" (fun () -> TestSuite.alone library assemblies project unlessRules surroundings)
    /// The tests run while the rules are proved.
    let whole library =
        flow {
            let! tests = Flow.sync (fun () -> if hasTests then tests library false else None) |> Flow.fork
            match Told.core project library sources with
            | None -> return None
            | Some(Told.Errors errors) -> return Some(Everything.withMistakes errors)
            | Some(Told.Program program) ->
                let checkerOf contents = Checks.Checker(Generate.Library.load assemblies, contents, surroundings)
                let rules = Everything.proveCore checkerOf program (memoryOf options)
                let! tests = Fiber.join tests
                return if hasTests && tests.IsNone then None else Some(Everything.together rules tests)
        }
        |> Flow.scoped
        |> Host.get
    if Files.now (FileSystem.directoryExists (Path.Combine(project, "tests", "recordings"))) then
        None
    else
        forElm options sources
        |> Option.bind (fun library ->
            let quick = if hasTests && not hasRules then tests library true else None
            match quick with
            | Some report -> Some(Everything.withTests report)
            | None -> whole library
            |> Option.map (fun answer -> Bootstrap.noticesUnder library.RepeatedImports sources, answer))

/// Says what one check finds, and gives the exit code. `stays` starts a process that goes on looking, if there may be
/// one, and says whether it did.
let private sayCheck (check: Resident.Check) say everywhere (stays: unit -> bool) =
    let codeOf said =
        match said with
        | Resident.Code code -> Some code
        | _ -> None
    let first = check.First()
    List.iter say first
    let stays = stays ()
    match List.tryPick codeOf first with
    | Some code -> code
    | None when stays && not everywhere ->
        say Resident.Later
        0
    | None ->
        let more = check.More(fun () -> true) |> Option.defaultValue [ Resident.Code 0 ]
        List.iter say more
        List.pick codeOf more

let private checkEverything (options: Options) (surroundings: Surroundings) =
    let project = options["--project"]
    let sources = read (Project.checks project)
    if sources.IsEmpty then
        problem $"""There are no Elm files under {Path.Combine(project, "src")}."""
    elif sources |> List.countBy _.Id |> List.exists (fun (_, count) -> count > 1) then
        problem "Module names must be unique across src/, checks/ and tests/. Rename a duplicate module."
    else
        let has = options.ContainsKey
        let everywhere = has "--all"
        let goesOn = has "--watch" || has "--stay"
        let last = LastAnswer(options, sources)
        let place = if has "--alone" || goesOn then None else memoryOf options
        let stays () = place.IsSome && Resident.start () |> Host.get
        let thorough catalog =
            let checker = makeChecker options surroundings catalog
            match memoryOf options with
            | _ when has "--watch" ->
                noticed catalog sources |> ignore
                watchEverything checker project everywhere
            | Some place when has "--stay" -> stay options catalog checker place
            | _ -> sayCheck (checkOnce catalog checker sources everywhere) (tell last.Keep) everywhere stays
        let all () =
            match (if goesOn then None, verificationCatalog options () else mistakesAndCatalog options sources) with
            | Some(notices, errors), _ ->
                let answer = Everything.withMistakes errors
                List.iter Say.asideLine notices
                Say.text (Everything.text answer)
                // The next check comes after an edit, and then finds one that remembers.
                stays () |> ignore
                Everything.exitCode answer
            | None, Error problems -> problem (Diagnostics.text problems)
            | None, Ok catalog -> thorough catalog
        /// Only for whoever goes on with a process that stays: that looks for what is missing.
        let alone () =
            match (if everywhere || place.IsNone then None else fromElm options surroundings sources) with
            | None -> all ()
            | Some(notices, answer) ->
                match Everything.exitCode answer with
                | 0 when not (stays ()) -> all ()
                | code ->
                    List.iter Say.asideLine notices
                    Say.text (Everything.text answer)
                    if code <> 0 then stays () |> ignore
                    elif answer.Says then tell ignore Resident.Later
                    code
        match (if everywhere || goesOn then None else last.Find()) with
        | Some(notices, words) ->
            List.iter Say.asideLine notices
            Say.text words
            0
        | None ->
            let running =
                place
                |> Option.bind (fun place ->
                    Resident.ask project (Resident.nameOf place.Key) everywhere (tell last.Keep) |> Host.get)
            running |> Option.defaultWith alone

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

/// The program with what is said about its sources, unless the compiler in F# has to make it or say what is wrong.
let private quickly (options: Options) place name sources purpose : KeptProgram.Program option =
    forElm options sources
    |> Option.bind (fun library ->
        Assembled.build place name options["--project"] library sources purpose
        |> Option.map (fun image -> {
            Notices = Bootstrap.noticesUnder library.RepeatedImports sources
            Image = image
        }))

/// Every error in these sources of a project, after what is only good to know of them.
let private errorsIn (options: Options) (sources: SourceFile list) : Result<Diagnostic list, Diagnostic list> =
    let quickly =
        forElm options sources
        |> Option.bind (fun library ->
            Told.errors options["--project"] library Project.Part.Program
            |> Option.map (fun errors -> Bootstrap.noticesUnder library.RepeatedImports sources, errors))
    match quickly with
    | Some(notices, errors) ->
        List.iter Say.asideLine notices
        Ok errors
    | None ->
        catalog options () |> Result.map (fun catalog -> (Session.check (noticed catalog sources) catalog).Diagnostics)

let private buildAssembly (options: Options) =
    let place = if options.ContainsKey "--short-paths" then id else place options["--project"]
    let name = options |> Map.tryFind "--name" |> Option.defaultValue "Program"
    let sources = read (Project.sources options["--project"])
    let refuse problems =
        Say.text (
            if Map.tryFind "--format" options = Some "msbuild" then
                forMsBuild options["--project"] problems
            else
                problems
        )
        1
    let slowly () =
        match catalog options () with
        | Error problems -> problem (Diagnostics.text problems)
        | Ok catalog ->
            let sources = noticed catalog sources
            match Build.programAt place name catalog (assemblies options) sources (purpose options) with
            | Ok image -> writeMaking options["--out"] image 0
            | Error problems -> refuse problems
    match quickly options place name sources (purpose options) with
    | Some program ->
        List.iter Say.asideLine program.Notices
        writeMaking options["--out"] program.Image 0
    | None ->
        match errorsInElm options Project.Part.Program sources with
        | Some(notices, errors) ->
            List.iter Say.asideLine notices
            refuse (Diagnostics.text errors)
        | None -> slowly ()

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
    let keep program =
        // A library may have changed while the compiler was reading.
        match before with
        | Some made when key () = before -> KeptProgram.keep origin made program |> Host.get
        | _ -> ()
        Ok program
    let slowly () =
        match catalog options () with
        | Error problems -> Error(problem (Diagnostics.text problems))
        | Ok catalog ->
            let notices = Bootstrap.notices catalog sources |> List.ofSeq
            match buildToRun options catalog assemblies sources with
            | Error problems ->
                List.iter Say.asideLine notices
                Say.text problems
                Error 1
            | Ok image -> keep { Notices = notices; Image = image }
    match before |> Option.bind (fun key -> KeptProgram.find origin key |> Host.get) with
    | Some program -> Ok program
    | None ->
        let place = place options["--project"]
        match quickly options place "Program" sources (Build.Purpose.Run(runMain options)) with
        | Some program -> keep program
        | None ->
            match errorsInElm options Project.Part.Program sources with
            | Some(notices, errors) ->
                List.iter Say.asideLine notices
                Say.text (Diagnostics.text errors)
                Error 1
            | None -> slowly ()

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

let rec private answer (surroundings: Surroundings) (arguments: string list) : int =
    match arguments with
    | [ "--internal-check-replay"; image; home ] -> ChecksReplay.worker Host.live.Console image home
    | [ "--internal-value-replay"; image; evaluation; memory; output; fuzz; shrink ] ->
        TestWorker.serve Host.live.Console image {
            EvaluationMilliseconds = Int32.Parse evaluation
            MemoryBytes = Int64.Parse memory
            OutputBytes = Int32.Parse output
            FuzzMilliseconds = Int32.Parse fuzz
            ShrinkMilliseconds = Int32.Parse shrink
        }
    | [ "help" ]
    | [ "--help" ]
    | [ "-h" ] ->
        Say.text Usage.overview
        0
    | command :: rest when rest |> List.takeWhile ((<>) "--") |> List.contains "--help" ->
        Say.text (Usage.about command)
        0
    | command :: rest when rest |> List.takeWhile ((<>) "--") |> List.contains "--timings" ->
        let index = rest |> List.findIndex ((=) "--timings")
        Timings.told command (fun () -> answer surroundings (command :: List.removeAt index rest))
    | [ "prepare" ] ->
        match Native.compiler |> Host.run with
        | Ok _ -> 0
        | Error reason ->
            Say.asideLine (reason.TrimEnd())
            1
    | "new" :: rest -> NewProject.run rest
    | "install" :: rest -> Install.run rest
    | "inspect" :: rest -> runInspect surroundings rest
    | "docs" :: rest -> docs rest
    | "replay" :: rest -> Replay.run Host.live.Console surroundings rest
    | "format" :: rest -> Format.run surroundings.Formatter rest
    | "convert" :: rest -> Format.convert rest
    | "bind" :: rest -> Bind.run rest
    | "messages" :: rest -> MessageElm.run rest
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
                problem (Usage.about command)
            else
                let name = options |> Map.tryFind "--name" |> Option.defaultValue "Program"
                let question = Service.buildProject options["--project"] name (Map.tryFind "--main" options)
                askRunning options question (showBuild format)
        | "build", Some options when
            options.ContainsKey "--project" && options.ContainsKey "--out" && not (options.ContainsKey "--pipe")
            ->
            let target = options |> Map.tryFind "--target" |> Option.defaultValue "dotnet"
            if target <> "dotnet" && target <> "native" then
                problem (Usage.about command)
            elif target = "native" && not (OperatingSystem.IsLinux()) then
                problem "Native programs can only be made on Linux so far. Leave --target out for one that .NET runs."
            elif target = "dotnet" && not (options.ContainsKey "--release") then
                buildAssembly options
            else
                match catalog options () with
                | Error problems -> problem (Diagnostics.text problems)
                | Ok catalog when options.ContainsKey "--release" && not (releaseGate options catalog surroundings) -> 1
                | Ok catalog when target = "native" -> buildNative options catalog
                | Ok _ -> buildAssembly options
        | "effects", Some options when options.ContainsKey "--project" -> effects options
        | "prove", Some options when options.ContainsKey "--project" ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            let sources = read (Project.checks options["--project"])
            if format <> "text" && format <> "json" then
                problem (Usage.about command)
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
                problem (Usage.about command)
            elif options.ContainsKey "--fresh" then
                let sources = read (Project.sources options["--project"])
                if sources.IsEmpty then
                    problem $"""There are no Elm files under {Path.Combine(options["--project"], "src")}."""
                else
                    match errorsIn options sources with
                    | Error problems -> problem (Diagnostics.text problems)
                    | Ok errors ->
                        Say.text (
                            if format = "json" then
                                Diagnostics.json (Diagnostics.lineAt sources) errors
                            else
                                Diagnostics.text errors
                        )
                        if errors.IsEmpty then 0 else 1
            else
                askRunning options (Service.checkProject options["--project"]) (show format)
        | _ -> problem (Usage.about command)
    | [] -> problem Usage.overview

[<EntryPoint>]
let main arguments =
    let surroundings, variables = Host.readSurroundings ()
    match List.ofArray arguments with
    | ("serve" | "language-server" | "mcp") :: _ -> Collector.ensure variables
    | _ -> ()
    answer surroundings (List.ofArray arguments)
