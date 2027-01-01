module DotElm.Cli.Program

open System
open System.IO
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.RegularExpressions
open System.Threading
open Axial
open Axial.FileSystem
open Axial.Network
open DotElm.Programs
open DotElm.Cli.Sources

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
        | ("--fresh" | "--short-paths" | "--z3" | "--list" as name) :: rest
        | ("--release" | "--watch" | "--all" | "--alone" | "--stay" | "--aot" | "--fix" as name) :: rest ->
            read (found.Add(name, "")) rest
        | ("--library" | "--assembly" as name) :: value :: rest -> read (add name value found) rest
        | ("--project" | "--out" | "--main" | "--name" | "--target" | "--as" | "--pipe" as name) :: value :: rest
        | ("--format" | "--count" | "--seed" | "--test" as name) :: value :: rest
        | ("--review" | "--since" | "--for" | "--cc" | "--why" as name) :: value :: rest ->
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
            let folders = (several "--library" options @ settings.Libraries) |> List.distinct
            let! isLibrary = Catalogs.isLibrary project
            let! assemblies = settings.Libraries |> Flow.traverse ForeignPurity.assembly |> Flow.map (List.choose id)
            let! listed = Catalogs.listed project settings.Libraries
            let library: Native.Own = {
                RepeatedImports = settings.RepeatedImports
                Unwritten = Settings.Unwritten.NotAsked
                Folders = folders
                Code = []
                Listed = listed
                IsLibrary = isLibrary
            }
            let regular = (several "--assembly" options @ assemblies) |> List.distinct
            let! bound = InlineForeign.prepare project library regular
            let options =
                folders |> List.fold (fun opts folder -> add "--library" folder opts) (options.Remove "--library")
            return
                (regular @ bound)
                |> List.distinct
                |> List.fold (fun opts path -> add "--assembly" path opts) (options.Remove "--assembly")
        }
        |> Host.run

let private problem (message: string) =
    Say.asideLine (message.TrimEnd())
    2

/// Reads the application's sources, or reports the file that could not be read.
let private read (sources: Flow<Host.Host, FileSystemError, SourceFile list>) =
    match Host.run sources with
    | Ok sources -> sources
    | Error problem -> raise (Host.GivenUp(string problem))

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
    typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode
    @ (several "--assembly" options
       |> List.map (Path.GetFullPath >> Reflection.Assembly.LoadFrom)
       |> List.filter (fun found ->
           not (List.contains found (typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode))
           && found.IsDefined(typeof<DotElm.ElmPackageAttribute>, false)))

/// What the compiler has to know of a project beside its files.
let private libraryOf (options: Options) : Native.Own =
    let known = flow {
        let! settings = Settings.read options["--project"]
        let! listed = Catalogs.listed options["--project"] settings.Libraries
        let! isLibrary = Catalogs.isLibrary options["--project"]
        return settings, listed, isLibrary
    }
    match Host.run known with
    | Ok(settings, listed, isLibrary) -> {
        RepeatedImports = settings.RepeatedImports
        Unwritten = Settings.Unwritten.NotAsked
        Folders = several "--library" options
        Code = assemblies options |> List.except (typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode)
        Listed = listed
        IsLibrary = isLibrary
      }
    | Error reason -> raise (Host.GivenUp reason)

/// The same for whoever wants to know whether the project is right. A program without its signatures runs all the same.
let private libraryToCheck (options: Options) : Native.Own =
    match Settings.read options["--project"] |> Host.run with
    | Ok settings -> { libraryOf options with Unwritten = settings.Unwritten }
    | Error reason -> raise (Host.GivenUp reason)

/// The sources, after telling what is no error but should be known.
let private noticed library sources =
    Everything.notices library sources |> List.iter Say.asideLine
    sources

/// The same beside other work, and told before what that says.
let private noticedBeside library sources (work: unit -> 'made) =
    let notices, made = OwnThreads.both (fun () -> Everything.notices library sources) work
    List.iter Say.asideLine notices
    made

let private orFail (work: Flow<Host.Host, string, 'result>) =
    match Host.run work with
    | Ok result -> result
    | Error reason -> raise (Host.GivenUp reason)

/// Errors in the form asked for, and the exit code.
let private sayErrors (options: Options) sources (errors: Diagnostic list) =
    let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
    Say.text (
        match format with
        | "json" -> Diagnostics.json (Diagnostics.lineAt sources) errors
        | "msbuild" -> forMsBuild options["--project"] (Diagnostics.text errors)
        | _ -> Diagnostics.text errors
    )
    if errors.IsEmpty then 0 else 1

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
        match Inspect.start options["--project"] (libraryToCheck options) (assemblies options) surroundings with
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

/// `docs`: what there is to use, a module or a name of one, or all of it as pages. `derived`: code made for types.
let private asked answer (arguments: string list) =
    let rec split (found: Options) words arguments =
        match arguments with
        | "--project" as name :: value :: rest -> split (found.Add(name, value)) words rest
        | "--library" as name :: value :: rest -> split (add name value found) words rest
        | word :: rest -> split found (word :: words) rest
        | [] -> found, List.rev words
    let options, words = split Map.empty [] arguments
    let options = if options.ContainsKey "--project" then options else options.Add("--project", ".")
    match withLibraries options with
    | Error reason -> problem reason
    | Ok options ->
        match answer options["--project"] (libraryOf options) words with
        | Ok text ->
            Say.text text
            0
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

/// `mutate`: only informs, so that weak conditions never block anyone.
let private mutate (options: Options) (surroundings: Surroundings) =
    let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
    let whole name fallback =
        match Map.tryFind name options with
        | None -> Some fallback
        | Some value ->
            match Int32.TryParse value with
            | true, number -> Some number
            | _ -> None
    match whole "--count" Missing.defaults.Count, whole "--seed" Missing.defaults.Seed with
    | _ when format <> "text" && format <> "json" -> problem (Usage.about "mutate")
    | None, _
    | _, None -> problem "--count and --seed take whole numbers."
    | Some count, _ when count < 1 || count > 2000 -> problem "Mutation count must be between 1 and 2000."
    | Some count, Some seed ->
        let project, library = options["--project"], libraryOf options
        let sources = read (Project.checks project)
        match Native.errors project library Project.Part.Everything |> orFail with
        | [] ->
            let settings: Missing.Settings = { Count = count; Seed = seed }
            let known, always = Proving.Known [], (fun () -> true)
            let found =
                Missing.look known always project library (assemblies options) sources surroundings settings Set.empty
                |> orFail
            Say.text (if format = "json" then Missing.json settings found else Missing.text settings found)
            0
        | errors -> problem (Diagnostics.text errors)

/// Writes the lines that are missing, and says beside the answer which files have them.
let private writeMissing (options: Options) =
    let library = { libraryOf options with Unwritten = Settings.Unwritten.Refused }
    match MissingLines.write options["--project"] library |> Host.run with
    | Error reason -> raise (Host.GivenUp reason)
    | Ok written -> written |> List.iter Say.asideLine

let private test (options: Options) (surroundings: Surroundings) =
    if options.ContainsKey "--fix" then writeMissing options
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
        Set.ofList [ "--project"; "--test"; "--seed"; "--count"; "--format"; "--library"; "--assembly"; "--fix" ]
    if format <> "text" && format <> "json" then
        invalid "--format must be text or json."
    elif options.Keys |> Seq.exists (allowed.Contains >> not) then
        invalid "An option is not supported by test."
    else
        match whole "--seed" 0, whole "--count" 100 with
        | Some seed, Some count ->
            let settings = { Verification.defaults with Seed = seed; Count = count }
            let project = options["--project"]
            let sources = read (Project.checks project)
            TestSuite.run (libraryOf options) (assemblies options) surroundings project selection settings sources
            |> render
        | _ -> invalid "--seed and --count must be signed 32-bit integers."

/// The only command that writes snapshot files and approved recordings.
let private approve (options: Options) (surroundings: Surroundings) =
    let project, library, assemblies = options["--project"], libraryOf options, assemblies options
    let selection = Map.tryFind "--test" options
    let sources = read (Project.checks project)
    match Native.errors project library Project.Part.Everything |> orFail with
    | _ :: _ as errors -> problem (Diagnostics.text errors)
    | [] ->
        let runsSnapshots =
            List.exists TestSuite.isSuite sources
            && (match selection with
                | Some chosen -> not (Kept.matchesKept project chosen)
                | None -> true)
        let snapshots =
            if runsSnapshots then
                match TestSuite.approve library assemblies surroundings project selection sources with
                | Error reason -> Error reason
                | Ok result -> Ok result
            else
                Ok([], None)
        match snapshots with
        | Error reason -> problem ("A snapshot could not be written: " + reason)
        | Ok(writtenSnapshots, unfinishedSnapshots) ->
            match Kept.approve project library assemblies surroundings selection with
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

/// The rules, conditions and checks as they were at the git commit given by --since, reviewed from the project's files
/// at
/// that commit, and what to call them. Without --since there are none, so every rule is listed as new.
let private reviewBefore (options: Options) library surroundings : Result<string * string, string> =
    match Map.tryFind "--since" options with
    | None -> Ok("[]", "every rule, as no --since commit was given")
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
                match Proving.review surroundings folder library earlier "" "[]" |> Host.run with
                | Error reason -> Error reason
                | Ok(Error problems) ->
                    Error(
                        $"--since {reference}: the project at that commit does not check:\n"
                        + Diagnostics.text problems
                    )
                | Ok(Ok(_, review)) -> Ok review.Rules)
            |> Result.map (fun before -> before, $"changes since {reference}")
        finally
            Files.now (FileSystem.deleteDirectory folder true)

/// The project's tests, when it has any: a release needs every one of them to run and pass.
let private releaseTests (options: Options) library sources surroundings =
    if not (List.exists TestSuite.isSuite sources) then
        true
    else
        let report =
            let project, assemblies = options["--project"], assemblies options
            TestSuite.run library assemblies surroundings project None Verification.defaults sources
        Say.aside (Verification.text report)
        let accepted = Verification.releaseDecision report
        if not accepted then Say.asideLine "Release blocked: a test did not pass."
        accepted

/// `build --release` first runs the full check: it goes on only when every condition and check is proved or is an
/// approved exception, and names each approved one. Anything that blocks is printed with what to do about it.
let private releaseGate (options: Options) surroundings =
    let project, library = options["--project"], libraryOf options
    let sources = read (Project.checks project)
    match ReleaseGate.read project |> Host.run with
    | Error reason ->
        Say.asideLine reason
        false
    | Ok exceptions ->
        match Proving.prove (Proving.Known []) surroundings project library sources |> orFail with
        | Error problems ->
            Say.aside (Diagnostics.text problems)
            false
        | Ok report ->
            Say.asideLine (ReleaseGate.evidence report)
            match ReleaseGate.judge report.Answers exceptions with
            | Ok approved ->
                for line in approved do
                    Say.asideLine line
                releaseTests options library sources surroundings
            | Error blocking ->
                Say.asideLine "Release blocked:"
                for line in blocking do
                    Say.asideLine $"  {line}"
                false

let private purpose (options: Options) =
    match Map.tryFind "--main" options with
    | Some main -> Assembled.Run main
    | None -> Assembled.Call

/// `build --target c`.
let private buildNative (options: Options) =
    let main = options |> Map.tryFind "--main" |> Option.defaultValue "Main.main"
    let library = libraryOf options
    let sources = read (Project.sources options["--project"]) |> noticed library
    if Native.isFirst () then
        Say.asideLine "The first native program takes a minute or two: the compiler for it is made first."
    let destination = Map.tryFind "--for" options
    let selected = Map.tryFind "--cc" options
    match Native.build options["--project"] library main options["--out"] destination selected |> Host.run with
    | Ok(Ok()) -> 0
    | Ok(Error errors) -> sayErrors options sources errors
    | Error reason ->
        Say.asideLine (reason.TrimEnd())
        1

/// `effects`: what the program can get to outside itself, whether or not a run goes that far.
let private effects (options: Options) =
    let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
    if format <> "text" && format <> "json" then
        problem (Usage.about "effects")
    else
        let library = libraryOf options
        let sources = read (Project.sources options["--project"]) |> noticed library
        let wanted =
            match purpose options with
            | Assembled.Run main -> $"effects {main}"
            | Assembled.Call -> "effects"
        match Native.assembly options["--project"] library Project.Part.Program [] wanted |> orFail with
        | Error(Native.Errors errors) -> sayErrors options sources errors
        | Error Native.HasRules -> invalidOp "Only tests are refused for the rules of a project."
        | Error(Native.Mistake reason) -> raise (Host.Mistaken reason)
        | Ok(said, _) when format = "json" ->
            Say.line said
            0
        | Ok(said, _) ->
            let found = JsonNode.Parse(said).AsArray()
            if found.Count = 0 then Say.line "No effects."
            for effect in found do
                let text (name: string) = effect[name].ToString()
                if text "kind" = "pure" then
                    let calls = if text "name" = text "function" then "" else $""" calls {text "name"}"""
                    let unchecked =
                        match effect["reason"] with
                        | null -> ""
                        | reason -> $", unchecked: {reason.GetValue<string>()}"
                    Say.line $"""pure: {text "function"}{calls} at {text "path"}:{text "line"}{unchecked}"""
                else
                    let kind = if text "kind" = "service" then "service " else ""
                    let site = $"""{text "path"}:{text "line"}"""
                    Say.line $"""{kind}{text "name"}: {text "function"}, used by {text "owner"} at {site}"""
            0

let private originOf (options: Options) main : KeptProgram.Origin = {
    Project = options["--project"]
    Main = main
    Root = Project.libraries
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

/// A good answer of `check` in words, which is given again while nothing that it depends on changed.
type private KeptAnswer(name: string, options: Options, sources: SourceFile list) =
    // Beside the programs that `run` keeps, which have the names of modules.
    let origin = originOf options name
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

/// Everything that a check said, with what the search found.
let private lastAnswer options sources = KeptAnswer("check", options, sources)

/// What a check said before the search. A checker that stays needs seconds to begin, and until then this answers.
let private firstAnswer options sources = KeptAnswer("first-check", options, sources)

/// One check: its answer, and then the rules that are missing.
let private checkOnce (checker: Everything.Checker) (sources: SourceFile list) everywhere : Resident.Check =
    let mutable isRight = false
    let first () =
        let answer = Timing.step "the answer" (fun () -> checker.Check sources)
        let code = Everything.exitCode answer
        isRight <- code = 0 && answer.Says
        List.map Resident.Aside (Timing.step "notices" (fun () -> checker.Notices sources))
        @ Resident.Text(Everything.text checker.Project answer) :: (if isRight then [] else [ Resident.Code code ])
    let more go =
        match checker.Gaps(sources, Everything.changes, everywhere, go) with
        | Ok gaps when go () -> Some [ Resident.Text(Everything.gapsText gaps); Resident.Code 0 ]
        | Ok _ -> None
        | Error reason -> Some [ Resident.Aside reason; Resident.Code 2 ]
    { First = first; More = more; Found = fun () -> None }

/// Passes on what a check says. `keep` is given the notices and the words of a good one, and `keepFirst` those of one
/// whose search goes on.
let private told keepFirst (keep: string list * string -> unit) (toOutput: string -> unit) (toErrors: string -> unit) =
    let notices, words = ResizeArray<string>(), Text.StringBuilder()
    let say said =
        match said with
        | Resident.Text part ->
            words.Append part |> ignore
            toOutput part
        | Resident.Aside part ->
            notices.Add(part.TrimEnd())
            toErrors (part.TrimEnd())
        | Resident.Code 0 -> keep (List.ofSeq notices, words.ToString())
        | Resident.Later ->
            toOutput Resident.Searching
            keepFirst (List.ofSeq notices, words.ToString())
        | Resident.Code _ -> ()
    say

let private tell keepFirst keep = told keepFirst keep Say.text Say.asideLine

let private makeChecker (options: Options) (surroundings: Surroundings) (library: Native.Own) isAskedAgain =
    let project, assemblies = options["--project"], assemblies options
    // What it adds to a program to look into it has no signatures.
    let unasked = { library with Unwritten = Settings.Unwritten.NotAsked }
    let recordings = Kept.Checker(project, unasked, assemblies, surroundings)
    let memory = memoryOf options
    new Everything.Checker(
        project,
        library,
        assemblies,
        surroundings,
        recordings = recordings.Check,
        ?memory = memory,
        isAskedAgain = isAskedAgain
    )

let private watchEverything (checker: Everything.Checker) project everywhere =
    use stop = new DotElm.StopSignals()
    Everything.watch checker everywhere ((Project.checksReader project).Poll Say.aside) Say.text
    |> _.RunSynchronously(Host.live, stop.Token)
    |> ignore
    0

/// What keeps these files from being a program at all.
let private unusable project (sources: SourceFile list) =
    if sources.IsEmpty then
        Some $"""There are no Elm files under {Path.Combine(project, "src")}."""
    elif sources |> List.countBy _.Id |> List.exists (fun (_, count) -> count > 1) then
        Some "Module names must be unique across src/, checks/ and tests/. Rename a duplicate module."
    else
        None

let private isWrong (said: Resident.Said list) =
    said
    |> List.exists (function
        | Resident.Code code -> code <> 0
        | _ -> false)

/// Answers for as long as someone asks. Its files are read again for each question.
let private stay (options: Options) surroundings (place: Remembered.Place) =
    let project, library = options["--project"], libraryToCheck options
    use checker = makeChecker options surroundings library true
    let reader = Project.checksReader project
    /// It keeps what it read, and someone can ask while a search looks whether its files are still the same.
    let read () = Timing.step "reading the files" (fun () -> lock reader (fun () -> reader.Read() |> Host.run))
    /// The last program that was searched to the end, and what that gave.
    let mutable searched: (SourceFile list * Resident.Said list) option = None
    let check everywhere : Resident.Check * (unit -> bool) =
        let cannot reason : Resident.Check * (unit -> bool) =
            let said = [ Resident.Aside reason; Resident.Code 2 ]
            { First = (fun () -> said); More = (fun _ -> None); Found = fun () -> None }, (fun () -> false)
        match read () with
        | Error unread -> cannot (string unread)
        | Ok sources ->
            match unusable project sources with
            | Some reason -> cannot reason
            | None ->
                let check = checkOnce checker sources everywhere
                let mutable first = []
                let answerNow () =
                    first <- check.First()
                    first
                // What the command before this said about the same files. It is found again before the search.
                let isRefuted = searched |> Option.exists (fun (those, found) -> those = sources && isWrong found)
                let before = if everywhere || isRefuted then None else (firstAnswer options sources).Find()
                let answer () =
                    match before with
                    | Some(notices, words) -> List.map Resident.Aside notices @ [ Resident.Text words ]
                    | None -> answerNow ()
                let more go =
                    // Made here, as it takes a moment and by now the first answer has been given.
                    let last = lastAnswer options sources
                    let isSameTool = memoryOf options |> Option.exists (fun now -> now.Key = place.Key)
                    let keep = if isSameTool then last.Keep else ignore
                    if before.IsSome then answerNow () |> ignore
                    // What is not right after all is told to whoever asks next.
                    let found = if isWrong first then Some first else check.More go
                    found
                    |> Option.iter (fun found ->
                        searched <- Some(sources, found)
                        // Whoever asked has left by now. This is for a check after this process has ended.
                        List.iter (told ignore keep ignore ignore) (first @ found))
                    found
                let foundBefore () = searched |> Option.filter (fst >> (=) sources) |> Option.map snd
                { First = answer; More = more; Found = foundBefore }, (fun () -> read () = Ok sources)
    /// Whether `dotelm check --project` with nothing else would ask this one.
    let isFor tool =
        let plain = Map.ofList [ "--project", project ] |> withLibraries |> Result.toOption
        let folder: string = Path.TrimEndingDirectorySeparator AppContext.BaseDirectory
        tool = folder
        && plain |> Option.bind memoryOf |> Option.exists (fun now -> now.Key.AsSpan().SequenceEqual place.Key)
    use stop = new DotElm.StopSignals()
    Resident.stay project (Resident.nameOf place.Key) isFor check |> _.RunSynchronously(Host.live, stop.Token) |> ignore
    0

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

/// A check by this process, or what a check of the same program said before.
let private checkHere (options: Options) (surroundings: Surroundings) (place: Remembered.Place option) =
    let project, has = options["--project"], options.ContainsKey
    let sources = read (Project.checks project)
    match unusable project sources with
    | Some reason -> problem reason
    | None ->
        let everywhere = has "--all"
        let last, first = lastAnswer options sources, firstAnswer options sources
        let again (notices, words) =
            List.iter Say.asideLine notices
            Say.text words
        let stays () = place.IsSome && Resident.start () |> Host.get
        match (if everywhere || has "--watch" then None, None else last.Find(), first.Find()) with
        | Some whole, _ ->
            again whole
            0
        // The checker that was started with this answer may have ended since. When it is there, a second one leaves.
        | None, Some beforeSearch when stays () ->
            again beforeSearch
            Say.text Resident.Searching
            0
        | _ ->
            let library = libraryToCheck options
            use checker = makeChecker options surroundings library (has "--watch")
            if has "--watch" then
                noticed library sources |> ignore
                watchEverything checker project everywhere
            else
                sayCheck (checkOnce checker sources everywhere) (tell first.Keep last.Keep) everywhere stays

let private checkEverything (options: Options) (surroundings: Surroundings) =
    let project, has = options["--project"], options.ContainsKey
    if has "--fix" then writeMissing options
    match memoryOf options with
    | Some place when has "--stay" -> stay options surroundings place
    | place ->
        let place = if has "--alone" || has "--watch" then None else place
        // Whoever stays reads the files itself, so it is asked before anything is read here. It keeps what it finds.
        place
        |> Option.bind (fun place ->
            Resident.ask project (Resident.nameOf place.Key) (has "--all") (tell ignore ignore) |> Host.get)
        |> Option.defaultWith (fun () -> checkHere options surroundings place)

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

let private runMain (options: Options) = options |> Map.tryFind "--main" |> Option.defaultValue "Main.main"

let private buildAssembly (options: Options) =
    let place = if options.ContainsKey "--short-paths" then id else place options["--project"]
    let name = options |> Map.tryFind "--name" |> Option.defaultValue "Program"
    let library = libraryOf options
    let sources = read (Project.sources options["--project"])
    let build () = Assembled.build place name options["--project"] library sources (purpose options)
    match noticedBeside library sources build with
    | Ok image ->
        // Whoever refers to the program finds what it calls there, as MSBuild looks beside a reference for the rest.
        let beside = Path.GetDirectoryName(Path.GetFullPath options["--out"])
        let copied = flow {
            for made in several "--assembly" options |> List.filter InlineForeign.isMade do
                let! content = FileSystem.readAllBytes made
                do! Files.writeAtomic (Path.Combine(beside, Path.GetFileName made)) content
        }
        match writeMaking options["--out"] image 0, Host.run copied with
        | 0, Error reason -> problem $"The code for its .NET lines could not be written: {reason}"
        | code, _ -> code
    | Error errors -> sayErrors options sources errors

/// `build --as exe`.
let private buildExe (options: Options) =
    let project, library = options["--project"], libraryOf options
    let sources = read (Project.sources project)
    let run = Assembled.Run(runMain options)
    let build () = Assembled.build (place project) Standalone.Image project library sources run
    match noticedBeside library sources build with
    | Error errors -> sayErrors options sources errors
    | Ok image ->
        let kind = if options.ContainsKey "--aot" then Standalone.Kind.AheadOfTime else Standalone.Kind.WithDotnet
        match Standalone.make project kind (assemblies options) library.Code image options["--out"] |> Host.run with
        | Error reason ->
            Say.asideLine reason
            1
        | Ok warnings ->
            if not warnings.IsEmpty then
                Say.asideLine "Parts of its .NET code may not work with --aot. Try them, or leave --aot out:"
                List.iter Say.asideLine warnings
            0

/// What `build` makes, and with what, or why there is no such thing.
let private builder (options: Options) : Result<Options -> int, string> =
    let given name usual = options |> Map.tryFind name |> Option.defaultValue usual
    let target = given "--target" "dotnet"
    let isC, isAot = (target = "c"), options.ContainsKey "--aot"
    match target, given "--as" (if isC then "exe" else "dll") with
    | "c", _ when not (OperatingSystem.IsLinux() || OperatingSystem.IsWindows()) ->
        Error "Build a program through C on Linux or Windows. `--for win-x64` on Linux uses Zig."
    | "c", _ when options.ContainsKey "--for" && options["--for"] <> "win-x64" ->
        Error "The C cross-build destination is `--for win-x64`. Leave --for out to build for this computer."
    | "c", _ when options.ContainsKey "--cc" && (options.ContainsKey "--for" || OperatingSystem.IsWindows()) ->
        Error "Leave --cc out for Windows programs. They are made with Zig."
    | "c", _ when options.ContainsKey "--cc" && not (List.contains options["--cc"] [ "gcc"; "clang"; "ftlc" ]) ->
        Error "Name gcc, clang or ftlc with --cc."
    | "dotnet", _ when options.ContainsKey "--for" || options.ContainsKey "--cc" ->
        Error "--for and --cc are for `dotelm build --target c`."
    | "c", "dll" -> Error "--target c always makes a program that runs by itself. Leave --as out."
    | "c", "exe" when isAot -> Error "With --target c a program is always compiled ahead of time. Leave --aot out."
    | "c", "exe" -> Ok buildNative
    | "dotnet", "dll" when isAot -> Error "--aot is for a program that runs by itself: add --as exe."
    | "dotnet", "dll" -> Ok buildAssembly
    | "dotnet", "exe" -> Ok buildExe
    | ("c" | "dotnet"), other -> Error $"--as is dll or exe, not {other}."
    | other, _ -> Error $"--target is dotnet or c, not {other}."

let private buildToRun (options: Options) library sources =
    let place = place options["--project"]
    Assembled.build place "Program" options["--project"] library sources (Assembled.Run(runMain options))

/// The project's program: the kept one when nothing has changed, and otherwise a new one, which is kept.
let private programToRun (options: Options) : Result<KeptProgram.Program, int> =
    let origin = originOf options (runMain options)
    let sources = read (Project.sources options["--project"])
    // Without one, because a file cannot be read, making the program says which.
    let key () = KeptProgram.key origin sources |> Host.run |> Result.toOption
    let before = key ()
    match before |> Option.bind (fun key -> KeptProgram.find origin key |> Host.get) with
    | Some program -> Ok program
    | None ->
        let library = libraryOf options
        let notices, made =
            OwnThreads.both (fun () -> Everything.notices library sources) (fun () ->
                buildToRun options library sources)
        match made with
        | Error errors ->
            List.iter Say.asideLine notices
            Error(sayErrors options sources errors)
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
        use stop = new DotElm.StopSignals()
        let library = libraryOf options
        let files = Project.sourcesReader options["--project"]
        let build sources = buildToRun options library sources |> Result.mapError Diagnostics.text
        RunAgain.watch services (files.Poll Say.aside) build Say.aside
        |> _.RunSynchronously(Host.live, stop.Token)
        |> ignore
        stop.Code
    else
        match programToRun options with
        | Error code -> code
        | Ok program ->
            List.iter Say.asideLine program.Notices
            DotElm.Host.RunToEnd(DotElm.Host.Load(new MemoryStream(program.Image)), services ())

/// `serve`: keeps the compiler for one project until Ctrl+C.
let private serve (options: Options) =
    match Protocol.start options["--project"] (libraryOf options) with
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
    use input = Host.live.Console.OpenStandardInput()
    use output = Host.live.Console.OpenStandardOutput()
    LanguageServer.run input output (Map.tryFind "--project" options)

let private serveAgent (options: Options) (surroundings: Surroundings) =
    match Inspect.start options["--project"] (libraryToCheck options) (assemblies options) surroundings with
    | Error problems -> problem (Diagnostics.text problems)
    | Ok state ->
        use input = Host.live.Console.OpenStandardInput()
        use output = Host.live.Console.OpenStandardOutput()
        use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L, surroundings)
        Mcp.run input output (Inspect.Session(state, runner))

let private exitCode (report: Checks.Report) =
    if report.Answers |> List.forall (fun answer -> answer.Verdict = Checks.Verdict.Proved) then 0 else 1

/// `prove --why NAME`: what was tried for it.
let private explainRules (options: Options) (surroundings: Surroundings) format (wanted: string) =
    let project, library = options["--project"], libraryOf options
    let sources = read (Project.checks project)
    match Proving.explain surroundings project library sources wanted |> orFail with
    | Error errors -> sayErrors options sources errors
    | Ok(report, _) when report.Answers.IsEmpty ->
        problem $"No rule is about '{wanted}'. `dotelm prove --list` names every definition that has one."
    | Ok(report, conditions) ->
        let withQuestions = options.ContainsKey "--z3"
        if format = "json" then
            let answers = Checks.json (Diagnostics.lineAt sources) report |> JsonNode.Parse
            answers["why"] <- Why.json withQuestions conditions
            Say.text (answers.ToJsonString() + "\n")
        else
            Say.text (Checks.text report)
            if conditions.IsEmpty then
                Say.text "\nNo condition could be made of it, so nothing was asked of z3. The message above says why.\n"
            Say.text (Why.text withQuestions conditions)
        exitCode report

/// `prove`: every rule, and with --review what changed in them.
let private proveRules (options: Options) (surroundings: Surroundings) format =
    let project, library = options["--project"], libraryOf options
    let sources = read (Project.checks project)
    let answered () =
        match Map.tryFind "--review" options with
        | None ->
            Proving.prove (Proving.Known []) surroundings project library sources
            |> orFail
            |> Result.map (fun report -> report, None)
        | Some path ->
            match reviewBefore options library surroundings with
            | Error reason -> raise (Host.GivenUp reason)
            | Ok(before, title) ->
                Proving.review surroundings project library sources title before
                |> orFail
                |> Result.map (fun (report, review) -> report, Some(path, review.Text))
    if sources |> List.countBy _.Id |> List.exists (fun (_, count) -> count > 1) then
        problem "Module names must be unique across src/, checks/ and tests/. Rename a duplicate module."
    else
        match answered () with
        | Error errors -> sayErrors options sources errors
        | Ok(report, _) when report.Answers.IsEmpty ->
            problem (
                "No exposed Bool properties were found under checks/ or tests/. "
                + "Add a concrete Bool-returning property."
            )
        | Ok(report, _) when options.ContainsKey "--list" ->
            Say.text (Why.list report)
            exitCode report
        | Ok(report, review) ->
            Say.text (if format = "json" then Checks.json (Diagnostics.lineAt sources) report else Checks.text report)
            let code = exitCode report
            match review with
            | Some(path, text) -> writeMaking path (Text.Encoding.UTF8.GetBytes text) code
            | None -> code

/// How a command is used, after the options that it still needs.
let private incomplete (command: string) (options: Options option) =
    let usage = Usage.about command
    let given name = options |> Option.exists _.ContainsKey(name)
    let needed = [
        "--project DIR"
        if command = "build" && not (given "--pipe") then "--out FILE"
        if command = "serve" then "--pipe NAME"
    ]
    match needed |> List.filter (fun option -> not (given (option.Split(' ')[0]))) with
    | _ :: _ as missing when options.IsSome && usage.StartsWith "dotelm " ->
        let names = String.concat " and " missing
        $"dotelm {command} still needs {names}.\n\n{usage}"
    | _ -> usage

let private prepare work =
    match Host.run work with
    | Ok() -> 0
    | Error(reason: string) ->
        Say.asideLine (reason.TrimEnd())
        1

let rec private answer (surroundings: Surroundings) (arguments: string list) : int =
    match arguments with
    | [ "--internal-check-replay"; image ] -> RuleRuns.worker Host.live.Console image
    | [ "--internal-value-replay"; image; evaluation; memory; output; fuzz; shrink ] ->
        TestWorker.serve Host.live.Console image {
            EvaluationMilliseconds = Int32.Parse evaluation
            MemoryBytes = Int64.Parse memory
            OutputBytes = Int32.Parse output
            FuzzMilliseconds = Int32.Parse fuzz
            ShrinkMilliseconds = Int32.Parse shrink
        }
    | [ "help" | "--help" | "-h" ] ->
        Say.text Usage.overview
        0
    | [ "--version" ] ->
        Say.line Upgrade.version
        0
    | command :: rest when rest |> List.takeWhile ((<>) "--") |> List.contains "--help" ->
        Say.text (Usage.about command)
        0
    | command :: rest when rest |> List.takeWhile ((<>) "--") |> List.contains "--timings" ->
        let index = rest |> List.findIndex ((=) "--timings")
        Timings.told command (fun () -> answer surroundings (command :: List.removeAt index rest))
    | [ "prepare" ] -> prepare (Native.prepared |> Flow.map ignore)
    | [ "prepare"; "--for"; system ] -> prepare (Native.preparedFor system |> Flow.map ignore)
    | [ "prepare"; "--keep"; path ] -> prepare (Native.keep path)
    | "new" :: rest -> NewProject.run rest
    | "install" :: rest -> Install.run rest
    | "upgrade" :: rest -> Upgrade.run rest
    | "inspect" :: rest -> runInspect surroundings rest
    | "docs" :: rest -> asked Docs.answer rest
    | "derived" :: rest -> asked Docs.derived rest
    | "replay" :: rest -> Replay.run Host.live.Console surroundings rest
    | "format" :: rest -> Format.run rest
    | "convert" :: rest -> Format.convert rest
    | "bind" :: rest -> Bind.run rest
    | "messages" :: rest -> Messages.run rest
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
            | Some(Error reason) -> raise (Host.GivenUp reason)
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
            match builder options with
            | Error reason -> problem reason
            | Ok _ when options.ContainsKey "--release" && not (releaseGate options surroundings) -> 1
            | Ok build -> build options
        | "effects", Some options when options.ContainsKey "--project" -> effects options
        | "prove", Some options when options.ContainsKey "--project" ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            if format <> "text" && format <> "json" then
                problem (Usage.about command)
            else
                match Map.tryFind "--why" options with
                | Some wanted -> explainRules options surroundings format wanted
                | None -> proveRules options surroundings format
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
                    let library = libraryOf options
                    noticed library sources |> ignore
                    Native.errors options["--project"] library Project.Part.Program
                    |> orFail
                    |> sayErrors options sources
            else
                askRunning options (Service.checkProject options["--project"]) (show format)
        | _ -> problem (incomplete command options)
    | [] -> problem Usage.overview

[<EntryPoint>]
let main arguments =
    let surroundings, variables = Host.readSurroundings ()
    match List.ofArray arguments with
    | ("serve" | "language-server" | "mcp") :: _ -> Collector.ensure variables
    | _ -> ()
    try
        match Surroundings.mistake variables with
        | Some mistake -> problem mistake
        | None -> answer surroundings (List.ofArray arguments)
    with
    | Host.GivenUp reason -> problem reason
    | Host.Mistaken reason ->
        Say.asideLine (reason.TrimEnd())
        1
