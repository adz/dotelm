module DotElm.Cli.Program

open System
open System.IO
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.RegularExpressions
open System.Threading
open DotElm.Compiler
open DotElm.Compiler.Checking

let private usage =
    """dotelm build --project DIR --out FILE [--release] [--main Main.main] [--name NAME] [--format text|msbuild]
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
dotelm prove --project DIR [--full] [--format text|json] [--library DIR]... [--libraries DIR]
    [--review FILE] [--propose-lock FILE] [--rules-lock FILE --rules-signature FILE --rules-key FILE] [--background --full]
    Checks type rules and exposed Bool properties. Reviews and lock proposals never approve changes. Exit 0: all proved; 1: refuted or unknown; 2: request error.
dotelm serve --project DIR --pipe NAME [--library DIR]... [--assembly FILE]... [--libraries DIR]
    Keeps a compiler running for the project, until it is stopped with Ctrl+C.
dotelm check --project DIR (--pipe NAME | --fresh) [--format text|json] [--library DIR]... [--libraries DIR]
    Checks DIR/src, with the running compiler or from nothing. Exits with 1 when there are errors in the code.
dotelm language-server [--project DIR] [--library DIR]... [--libraries DIR]
    Serves an editor over standard input and output. Without --project it finds the elm.json around what the editor opens.
dotelm mcp --project DIR [--library DIR]... [--assembly FILE]... [--libraries DIR]
    Serves the look, uses, run, check, prove, format and mutate tools as an MCP server over standard input and output.
dotelm inspect --project DIR [--format text|json] (look|uses|run|check|prove|mutate) [JSON-arguments]
    One inspect operation as a command. The JSON arguments are the same object the MCP tools take.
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

let private options (arguments: string list) : Options option =
    let rec read (found: Options) arguments =
        match arguments with
        | [] -> Some found
        | ("--fresh" | "--full" | "--background" | "--short-paths" | "--release" as name) :: rest ->
            read (found.Add(name, "")) rest
        | ("--library" | "--assembly" as name) :: value :: rest ->
            read
                (found.Add(
                    name,
                    match Map.tryFind name found with
                    | Some earlier -> $"{earlier}{between}{value}"
                    | None -> value
                ))
                rest
        | ("--project" | "--out" | "--main" | "--name" | "--pipe" | "--libraries" | "--format" as name) :: value :: rest
        | ("--count" | "--seed" | "--review" | "--propose-lock" as name) :: value :: rest
        | ("--rules-lock" | "--rules-signature" | "--rules-key" as name) :: value :: rest ->
            read (found.Add(name, value)) rest
        | _ -> None
    read Map.empty arguments

let private several name (options: Options) =
    match Map.tryFind name options with
    | Some values -> List.ofArray (values.Split between)
    | None -> []

let private catalog (options: Options) () =
    Bootstrap.load (options |> Map.tryFind "--libraries" |> Option.defaultValue Project.libraries)
    |> List.foldBack (fun folder -> Result.bind (Bootstrap.add folder)) (List.rev (several "--library" options))

let private problem (message: string) =
    eprintfn "%s" (message.TrimEnd())
    2

/// Reads the application's sources, or reports the file that could not be read.
let private read includeNotices (what: unit -> SourceFile list) =
    try
        let sources = what ()
        if includeNotices then
            for notice in Conditions.notices (sources |> Seq.map (fun source -> source.Path, source.Text)) do
                eprintfn "%s" notice
        sources
    with
    | :? UnauthorizedAccessException
    | :? IOException as e ->
        eprintfn "%s" e.Message
        exit 2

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
            printf "%s" $"{{\"version\":1,\"diagnostics\":{diagnostics.GetRawText()}{notices}}}\n"
        else
            printf "%s" (root.GetProperty("text").GetString())
        if diagnostics.GetArrayLength() = 0 then 0 else 1

let private approvedRules (options: Options) =
    try
        match
            Map.tryFind "--rules-lock" options,
            Map.tryFind "--rules-signature" options,
            Map.tryFind "--rules-key" options
        with
        | None, None, None -> Ok [||]
        | Some payload, Some signature, Some key ->
            RulesReview.readApproved
                (File.ReadAllText key)
                (File.ReadAllText payload)
                (File.ReadAllText(signature).Trim())
        | _ -> Error "An approved lock requires --rules-lock, --rules-signature and the host-pinned --rules-key."
    with error ->
        Error("Cannot read approved rules: " + error.Message)

let private assemblies options =
    typeof<DotElm.Core.Order>.Assembly
    :: (several "--assembly" options
        |> List.map (Path.GetFullPath >> Reflection.Assembly.LoadFrom)
        |> List.filter (fun found ->
            found <> typeof<DotElm.Core.Order>.Assembly && found.IsDefined(typeof<DotElm.ElmPackageAttribute>, false)))

let private runInspect (arguments: string list) : int =
    let rec read (found: Options) arguments =
        match arguments with
        | ("--project" | "--format") as name :: value :: rest -> read (found.Add(name, value)) rest
        | ("--library" | "--assembly") as name :: value :: rest ->
            read
                (found.Add(
                    name,
                    match Map.tryFind name found with
                    | Some earlier -> $"{earlier}{between}{value}"
                    | None -> value
                ))
                rest
        | "--full" :: rest -> read (found.Add("--full", "")) rest
        | tool :: rest when not (tool.StartsWith("-", StringComparison.Ordinal)) -> Some(found, tool, rest)
        | _ -> None
    let one (options: Options) tool (argumentsJson: string) format =
        match Inspect.start options["--project"] (assemblies options) (catalog options) with
        | Error problems -> problem (Diagnostics.text problems)
        | Ok state ->
            use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L)
            let arguments =
                try
                    JsonNode.Parse argumentsJson
                with :? JsonException ->
                    JsonObject()
            match Inspect.call state runner tool arguments |> snd with
            | Inspect.Outcome.Bad message -> problem message
            | Inspect.Outcome.Good node ->
                if format = "json" then
                    printfn "%s" (node.ToJsonString())
                else
                    printfn "%s" (node.ToJsonString(JsonSerializerOptions(WriteIndented = true)))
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
            printfn "%s" reply
        else
            show "text" reply |> ignore
            for error in built.GetProperty("errors").EnumerateArray() do
                printfn "%s" (error.GetString())
        if built.GetProperty("loaded").GetBoolean() then 0 else 1

/// `mutate`: exits 1 only when a prover bug was found, so that weak conditions never block anyone.
let private mutate (options: Options) =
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
        let sources = read false (fun () -> Project.checks options["--project"])
        match catalog options () with
        | Error problems -> problem (Diagnostics.text problems)
        | Ok catalog ->
            let library = Generate.Library.load [ typeof<DotElm.Core.Order>.Assembly ]
            let settings: MutationTesting.Options = { Count = count; Seed = seed; Full = options.ContainsKey "--full" }
            match MutationTesting.run catalog library sources settings with
            | Error reason -> problem reason
            | Ok report ->
                printf "%s" (if format = "json" then MutationTesting.json report else MutationTesting.text report)
                if MutationTesting.hasBugs report then 1 else 0

/// `build --release` first runs the full check: it goes on only when every condition and check is proved or is an
/// approved exception, and names each approved one. Anything that blocks is printed with what to do about it.
/// Writes an output file, making its folders first, as `elm make` and `dotnet build` do.
let private writeMaking (path: string) (write: string -> unit) =
    let folder = Path.GetDirectoryName(Path.GetFullPath path)
    Directory.CreateDirectory folder |> ignore
    write path

let private releaseGate (options: Options) catalog =
    let sources = read false (fun () -> Project.checks options["--project"])
    match ReleaseGate.read options["--project"] with
    | Error reason ->
        eprintfn "%s" reason
        false
    | Ok exceptions ->
        match Build.properties catalog (assemblies options) false sources with
        | Error problems ->
            eprintf "%s" (Diagnostics.text problems)
            false
        | Ok report ->
            eprintfn "%s" (ReleaseGate.evidence report)
            match ReleaseGate.judge report.Answers exceptions with
            | Ok approved ->
                for line in approved do
                    eprintfn "%s" line
                true
            | Error blocking ->
                eprintfn "Release blocked:"
                for line in blocking do
                    eprintfn "  %s" line
                false

/// `serve`: keeps the compiler for one project until Ctrl+C.
let private serve (options: Options) =
    match Protocol.startWith options["--project"] (assemblies options) (catalog options) with
    | Error problems -> problem (Diagnostics.text problems)
    | Ok state ->
        use stop = new CancellationTokenSource()
        Console.CancelKeyPress.Add(fun pressed ->
            pressed.Cancel <- true
            stop.Cancel())
        (Service.serve options["--pipe"] state (fun () -> printfn "ready") stop.Token).Wait()
        0

[<EntryPoint>]
let main arguments =
    match List.ofArray arguments with
    | ("serve" | "language-server" | "mcp") :: _ -> Collector.ensure ()
    | _ -> ()
    match List.ofArray arguments with
    | [ "--internal-check-replay"; image; home; methodName ] -> ChecksReplay.worker image home methodName
    | "inspect" :: rest -> runInspect rest
    | "format" :: rest -> Format.run rest
    | "convert" :: rest -> Format.convert rest
    | command :: rest ->
        match command, options rest with
        | "serve", Some options when options.ContainsKey "--project" && options.ContainsKey "--pipe" -> serve options
        | "language-server", Some options ->
            let libraries = options |> Map.tryFind "--libraries" |> Option.defaultValue Project.libraries
            use input = Console.OpenStandardInput()
            use output = Console.OpenStandardOutput()
            LanguageServer.run input output (Map.tryFind "--project" options) libraries (catalog options)
        | "mcp", Some options when options.ContainsKey "--project" ->
            match Inspect.start options["--project"] (assemblies options) (catalog options) with
            | Error problems -> problem (Diagnostics.text problems)
            | Ok state ->
                use input = Console.OpenStandardInput()
                use output = Console.OpenStandardOutput()
                use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L)
                Mcp.run input output state runner
        | "inspect-evaluate", Some _ -> Evaluate.serve (Console.OpenStandardInput()) (Console.OpenStandardOutput())
        | "build", Some options when
            options.ContainsKey "--project" && options.ContainsKey "--pipe" && not (options.ContainsKey "--out")
            ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            if format <> "text" && format <> "json" then
                problem usage
            else
                try
                    use client = new Service.Client(options["--pipe"])
                    Service.buildProject
                        client
                        options["--project"]
                        (options |> Map.tryFind "--name" |> Option.defaultValue "Program")
                        (Map.tryFind "--main" options)
                    |> showBuild format
                with
                | :? IOException
                | :? TimeoutException ->
                    problem
                        $"""No compiler is running on the pipe "{options["--pipe"]}". Start one with dotelm serve."""
        | "build", Some options when
            options.ContainsKey "--project" && options.ContainsKey "--out" && not (options.ContainsKey "--pipe")
            ->
            match catalog options () with
            | Error problems -> problem (Diagnostics.text problems)
            | Ok catalog when options.ContainsKey "--release" && not (releaseGate options catalog) -> 1
            | Ok catalog ->
                let purpose =
                    match Map.tryFind "--main" options with
                    | Some main -> Build.Purpose.Run main
                    | None -> Build.Purpose.Call
                let place = if options.ContainsKey "--short-paths" then id else Project.place options["--project"]
                match
                    Build.programAt
                        place
                        (options |> Map.tryFind "--name" |> Option.defaultValue "Program")
                        catalog
                        (assemblies options)
                        (read true (fun () -> Project.sources options["--project"]))
                        purpose
                with
                | Ok image ->
                    writeMaking options["--out"] (fun path -> File.WriteAllBytes(path, image))
                    0
                | Error problems ->
                    printf
                        "%s"
                        (if Map.tryFind "--format" options = Some "msbuild" then
                             forMsBuild options["--project"] problems
                         else
                             problems)
                    1
        | "prove", Some options when options.ContainsKey "--project" ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            let sources = read false (fun () -> Project.checks options["--project"])
            if format <> "text" && format <> "json" then
                problem usage
            elif options.ContainsKey "--background" && not (options.ContainsKey "--full") then
                problem "Background analysis requires --full; it never delays a quick answer."
            elif
                [ "--review"; "--propose-lock" ]
                |> List.exists (fun output ->
                    Map.tryFind output options
                    |> Option.exists (fun path ->
                        [ "--rules-lock"; "--rules-signature"; "--rules-key" ]
                        |> List.exists (fun input ->
                            Map.tryFind input options
                            |> Option.exists (fun protectedPath ->
                                Path.GetFullPath path = Path.GetFullPath protectedPath))))
            then
                problem "A proposal must not overwrite an approved lock, signature or key."
            elif sources |> List.groupBy _.Id |> List.exists (fun (_, files) -> files.Length > 1) then
                problem "Module names must be unique across src/, checks/ and tests/. Rename a duplicate module."
            else
                match catalog options (), approvedRules options with
                | Error problems, _ -> problem (Diagnostics.text problems)
                | _, Error reason -> problem reason
                | Ok catalog, Ok approved ->
                    let checkedRules =
                        if
                            options.ContainsKey "--review"
                            || options.ContainsKey "--propose-lock"
                            || options.ContainsKey "--background"
                        then
                            Build.review
                                catalog
                                [ typeof<DotElm.Core.Order>.Assembly ]
                                (not (options.ContainsKey "--full"))
                                (options.ContainsKey "--background")
                                approved
                                sources
                            |> Result.map (fun (report, review, proposal) ->
                                Map.tryFind "--review" options
                                |> Option.iter (fun path ->
                                    writeMaking path (fun path -> File.WriteAllText(path, review)))
                                Map.tryFind "--propose-lock" options
                                |> Option.iter (fun path ->
                                    writeMaking path (fun path -> File.WriteAllText(path, proposal)))
                                report)
                        else
                            Build.properties
                                catalog
                                [ typeof<DotElm.Core.Order>.Assembly ]
                                (not (options.ContainsKey "--full"))
                                sources
                    match checkedRules with
                    | Error problems ->
                        printf
                            "%s"
                            (if format = "json" then
                                 Diagnostics.json (Diagnostics.lineAt sources) problems
                             else
                                 Diagnostics.text problems)
                        1
                    | Ok report when report.Answers.IsEmpty ->
                        problem
                            "No exposed Bool properties were found under checks/ or tests/. Add a concrete Bool-returning property."
                    | Ok report ->
                        printf
                            "%s"
                            (if format = "json" then
                                 Checks.json (Diagnostics.lineAt sources) report
                             else
                                 Checks.text report)
                        if report.Answers |> List.forall (fun answer -> answer.Verdict = Checks.Verdict.Proved) then
                            0
                        else
                            1
        | "mutate", Some options when options.ContainsKey "--project" -> mutate options
        | "check", Some options when
            options.ContainsKey "--project" && options.ContainsKey "--pipe" <> options.ContainsKey "--fresh"
            ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            if format <> "text" && format <> "json" then
                problem usage
            elif options.ContainsKey "--fresh" then
                let sources = read true (fun () -> Project.sources options["--project"])
                if sources.IsEmpty then
                    problem $"""There are no Elm files under {Path.Combine(options["--project"], "src")}."""
                else
                    match catalog options () with
                    | Error problems -> problem (Diagnostics.text problems)
                    | Ok catalog ->
                        let reply = Session.check sources catalog
                        printf
                            "%s"
                            (if format = "json" then
                                 Diagnostics.json (Diagnostics.lineAt sources) reply.Diagnostics
                             else
                                 Diagnostics.text reply.Diagnostics)
                        if reply.Diagnostics.IsEmpty then 0 else 1
            else
                try
                    use client = new Service.Client(options["--pipe"])
                    Service.checkProject client options["--project"] |> show format
                with
                | :? IOException
                | :? TimeoutException ->
                    problem
                        $"""No compiler is running on the pipe "{options["--pipe"]}". Start one with dotelm serve."""
        | _ -> problem usage
    | [] -> problem usage
