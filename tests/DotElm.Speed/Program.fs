/// Measures how long a running compiler takes to answer after an edit, and fails when a limit is passed.
module DotElm.Speed.Program

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests

let private digest (text: string) =
    Convert.ToHexStringLower(Security.Cryptography.SHA256.HashData(Text.Encoding.UTF8.GetBytes text))

let private source (name: string) text : SourceFile = {
    Id = { Package = Project.package; Name = [ name ] }
    Path = $"src/{name}.elm"
    Text = text
}

let private own: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = false
}

let private noneProject = Path.Combine(Path.GetTempPath(), $"dotelm-speed-none-{Guid.NewGuid():N}")

/// How many answers are timed, after those that only warm it up. An answer about 100,000 lines takes long enough that
/// a few tell its time.
let private warming, samples = 4, 9

let private textsOf (sources: SourceFile list) = sources |> List.map (fun item -> item.Path, item.Text)

let private checkAll (sources: SourceFile list) =
    Native.said noneProject own Project.Part.Program (textsOf sources) "check"
    |> Host.run
    |> Result.defaultWith (fun reason -> failwith reason)
    |> Told.read

type private Scenario = {
    Name: string
    Limit: float
    Edits: SourceFile array
    /// For each version: every error's path, code, expected and found.
    Errors: (string * string * string * string) list array
}

let private scenarios =
    let leaf version = source "Leaf000" (Workload.leaf version 0)
    let root version = source "Root" (Workload.root version)
    [
        {
            Name = "private edit"
            Limit = 500.
            Edits = [| leaf Workload.Two; leaf Workload.One |]
            Errors = [| []; [] |]
        }
        {
            Name = "private error"
            Limit = 500.
            Edits = [| leaf Workload.Wrong; leaf Workload.One |]
            Errors = [| [ "src/Leaf000.elm", "T001", "Int", "Bool" ]; [] |]
        }
        {
            Name = "public edit"
            Limit = 500.
            Edits = [| root Workload.WithReady; root Workload.Plain |]
            Errors = [| []; [] |]
        }
        {
            Name = "public errors"
            Limit = 500.
            Edits = [| root Workload.TextValue; root Workload.Plain |]
            Errors = [| [ for index in 0..8 -> $"src/Branch%02d{index}.elm", "T001", "number", "String" ]; [] |]
        }
    ]

exception private Failed of string
let private fail message = raise (Failed message)

let private median (sorted: float array) = sorted[sorted.Length / 2]

/// The program leaves signatures out, because working out types is what is measured. Hints about that are no errors.
let private errorsIn (found: JsonElement) =
    found.GetProperty("diagnostics").EnumerateArray()
    |> Seq.filter (fun one -> not (one.GetProperty("code").GetString().StartsWith 'L'))
    |> Seq.length

/// How long after a key an editor hears about the error it made, or that it is gone.
let private typing (application: SourceFile list) : float array =
    let folder = Directory.CreateTempSubdirectory("dotelm-speed").FullName
    try
        File.WriteAllText(Path.Combine(folder, "elm.json"), "{}")
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        for item in application do
            File.WriteAllText(Path.Combine(folder, item.Path), item.Text)
        use editor = new Editor.Editor(folder, [ "--project"; folder ])
        editor.Ask("initialize", {| capabilities = {| |} |}) |> ignore
        let leaf = "src/Leaf000.elm"
        editor.Open(leaf, Workload.leaf Workload.One 0)
        editor.Ask("workspace/symbol", {| query = "nothing has this name" |}) |> ignore
        while editor.Heard > 0 do
            editor.Hear() |> ignore
        let rec heardOfLeaf () =
            let found = editor.Hear().GetProperty "params"
            if found.GetProperty("uri").GetString() = editor.Uri leaf then found else heardOfLeaf ()
        [|
            for sample in 0 .. warming + samples - 1 do
                let text = Workload.leaf (if sample % 2 = 0 then Workload.Wrong else Workload.One) 0
                let watch = Stopwatch.StartNew()
                editor.Change(leaf, text)
                let found = heardOfLeaf ()
                let time = watch.Elapsed.TotalMilliseconds
                if errorsIn found <> 1 - sample % 2 then fail $"typing: {found}"
                if sample >= warming then time
        |]
        |> Array.sort
    finally
        Directory.Delete(folder, true)

/// Before the compiler starts in its own process, so that nothing else is going on.
let private rules application =
    match Rules.run application with
    | Ok times -> times
    | Error reason -> fail reason

/// A compiler in a process of its own, and the name of the pipe to reach it by.
let private serve () =
    let pipe = $"dotelm-speed-{Environment.ProcessId}"
    let start = ProcessStartInfo(Environment.ProcessPath, RedirectStandardOutput = true)
    if Path.GetFileNameWithoutExtension Environment.ProcessPath = "dotnet" then
        start.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "dotelm.dll"))
    else
        start.FileName <- Path.Combine(AppContext.BaseDirectory, "dotelm")
    for argument in [ "serve"; "--project"; "."; "--pipe"; pipe ] do
        start.ArgumentList.Add argument
    // These would replace the settings the compiler ships with, and some build environments set them.
    for name in List.ofSeq start.Environment.Keys do
        if name.StartsWith("DOTNET_GC", StringComparison.OrdinalIgnoreCase) then start.Environment.Remove name |> ignore
    let server = Process.Start start
    if server.StandardOutput.ReadLine() <> "ready" then fail "The compiler did not start."
    server, new PipeClient.Client(pipe)

let private timed (client: PipeClient.Client) (line: string) =
    let watch = Stopwatch.StartNew()
    let reply = client.Ask line
    let document = JsonDocument.Parse reply
    watch.Elapsed.TotalMilliseconds, document

let private run (arguments: string array) =
    let application = Workload.application |> List.map (fun (name, text) -> source name text)
    let lineCount = application |> List.sumBy (fun item -> item.Text |> Seq.filter ((=) '\n') |> Seq.length)
    if application.Length <> 100 || lineCount <> 100_000 then
        fail $"The workload has {application.Length} modules and {lineCount} lines."
    if arguments = [| "programs" |] then
        Programs.run application
        0
    elif arguments.Length >= 2 && arguments[0] = "opened" then
        Opened.run arguments[1]
    elif arguments.Length = 2 && arguments[0] = "folder" then
        let server, client = serve ()
        use server = server
        try
            use client = client
            Folder.run own arguments[1] (timed client)
        finally
            server.Kill()
    else
        let cold = Stopwatch.StartNew()
        let freshErrors = checkAll application
        let coldTime = cold.Elapsed.TotalMilliseconds
        if not freshErrors.IsEmpty then
            fail (String.Join("\n", (Diagnostics.text freshErrors).Split '\n' |> Array.truncate 20))
        let provedTimes, keptTimes = rules application

        let server, client = serve ()
        use server = server
        try
            use client = client
            let mutable version = 0L
            let mutable current = application |> List.map (fun item -> item.Id, item) |> Map.ofList
            let request (items: SourceFile list) =
                version <- version + 1L
                // Everything else is left as the compiler has it.
                Protocol.edit version Set.empty items
            let ask = timed client
            let first, reply = ask (request application)
            if reply.RootElement.GetProperty("diagnostics").GetArrayLength() <> 0 then
                fail "The first check found errors."
            reply.Dispose()

            let verify (scenario: Scenario) index (reply: JsonDocument) =
                let root = reply.RootElement
                let found =
                    Protocol.diagnostics (root.GetProperty "diagnostics")
                    |> List.map (fun item -> item.Path, item.Code, item.Expected, item.Found)
                if found <> scenario.Errors[index] then
                    fail $"{scenario.Name}: expected {scenario.Errors[index]}; found {found}"

            let results = [
                for scenario in scenarios do
                    for index in 0..1 do
                        let edit = scenario.Edits[index]
                        let _, reply = ask (request [ edit ])
                        verify scenario index reply
                        reply.Dispose()
                        // The same errors, in full, as checking this version of everything from nothing.
                        let sources = current.Add(edit.Id, edit) |> Map.toList |> List.map snd
                        let lineAt = Diagnostics.lineAt sources
                        let expected = Diagnostics.json lineAt (checkAll sources)
                        let actualReply = ask (request [ edit ]) |> snd
                        use actualReply = actualReply
                        let diagnostics = Protocol.diagnostics (actualReply.RootElement.GetProperty "diagnostics")
                        let actual = Diagnostics.json lineAt diagnostics
                        if expected <> actual then
                            fail $"{scenario.Name}: the running compiler and a fresh check disagree."
                    let times = [|
                        for sample in 0 .. warming + samples - 1 do
                            let index = sample % 2
                            let line = request [ scenario.Edits[index] ]
                            let time, reply = ask line
                            verify scenario index reply
                            reply.Dispose()
                            if sample >= warming then time
                    |]
                    let _, finalReply = ask (request [ scenario.Edits[1] ])
                    finalReply.Dispose()
                    scenario, Array.sort times
            ]
            let results =
                results @ [ { Name = "typing"; Limit = 500.; Edits = [||]; Errors = [||] }, typing application ]
            let reload = {
                Name = "edit to running"
                Limit = 1200.
                Edits = scenarios.Head.Edits
                Errors = [| []; [] |]
            }
            let buildRequest items =
                version <- version + 1L
                Protocol.build version Set.empty items "Program" None None
            let requireLoaded (reply: JsonDocument) =
                let built = reply.RootElement.GetProperty "build"
                if not (built.GetProperty("loaded").GetBoolean()) then
                    fail $"The development image did not start: {reply.RootElement}"
            let _, initialBuild = ask (buildRequest [])
            requireLoaded initialBuild
            initialBuild.Dispose()
            let reloadTimes =
                [|
                    for sample in 0 .. warming + samples - 1 do
                        let index = sample % 2
                        let time, reply = ask (buildRequest [ reload.Edits[index] ])
                        use reply = reply
                        verify reload index reply
                        requireLoaded reply
                        if sample >= warming then time
                |]
                |> Array.sort
            let proofs name limit times = { Name = name; Limit = limit; Edits = [||]; Errors = [||] }, times
            let results =
                results @ [ reload, reloadTimes; proofs "1000 rules" 5000. provedTimes; proofs "again" 1000. keptTimes ]
            // Memory must settle, whatever the number of edits.
            let memory () =
                server.Refresh()
                server.WorkingSet64 / 1_000_000L
            let leaf = scenarios.Head
            let after count =
                (for index in 0 .. count - 1 do
                    (snd (ask (buildRequest [ leaf.Edits[index % 2] ]))).Dispose())
                memory ()
            let early = after 10
            let late = after 20

            printfn "%-14s %8s %8s %8s %8s %8s" "milliseconds" "limit" "median" "p95" "min" "max"
            for scenario, times in results do
                printfn
                    "%-14s %8.0f %8.1f %8.1f %8.1f %8.1f"
                    scenario.Name
                    scenario.Limit
                    (median times)
                    times[times.Length * 95 / 100]
                    times[0]
                    (Array.last times)
            printfn
                "From nothing: %.0f in a new process, %.0f in the service. Service memory: %d MB, then %d MB after 20 more edits."
                coldTime
                first
                early
                late
            match List.ofArray arguments with
            | [ "--write"; path ] ->
                use stream = File.Create path
                use writer = new Utf8JsonWriter(stream, JsonWriterOptions(Indented = true))
                writer.WriteStartObject()
                writer.WriteNumber("lines", lineCount)
                writer.WriteNumber("seed", Workload.seed)
                writer.WriteString("sources", digest (String.Join("", Workload.application |> List.map snd)))
                writer.WriteString("runtime", Runtime.InteropServices.RuntimeInformation.FrameworkDescription)
                writer.WriteString("system", Runtime.InteropServices.RuntimeInformation.OSDescription)
                writer.WriteNumber("processors", Environment.ProcessorCount)
                writer.WriteNumber("coldMilliseconds", Math.Round(coldTime, 1))
                writer.WriteNumber("serviceMegabytes", late)
                writer.WriteStartObject "milliseconds"
                for scenario, times in results do
                    writer.WriteStartObject scenario.Name
                    for name, time in
                        [
                            "limit", scenario.Limit
                            "median", median times
                            "p95", times[times.Length * 95 / 100]
                            "min", times[0]
                            "max", Array.last times
                        ] do
                        writer.WriteNumber(name, Math.Round(time, 1))
                    writer.WriteEndObject()
                writer.WriteEndObject()
                writer.WriteEndObject()
            | _ -> ()
            match
                [
                    for scenario, times in results do
                        if median times > scenario.Limit then scenario.Name
                ]
            with
            | [] when float late <= float early * 1.5 -> 0
            | [] -> fail "The service keeps more memory the longer it runs."
            | slow -> fail $"""Over the limit: {String.Join(", ", slow)}."""
        finally
            server.Kill()

[<EntryPoint>]
let main arguments =
    // Not `exit`, which would leave the compiler that was started here running.
    try
        match arguments with
        | [| "steady" |] -> Steady.run own
        | [| "steady-server"; file |] -> Steady.serve file
        | [| "memory" |] ->
            Memory.run own noneProject [ for name, text in Workload.application -> $"src/{name}.elm", text ]
        | _ -> run arguments
    with Failed message ->
        eprintfn "%s" message
        1
