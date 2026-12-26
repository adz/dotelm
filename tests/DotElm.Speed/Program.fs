/// Measures how long a running compiler takes to answer after an edit, and fails when a limit is passed.
module DotElm.Speed.Program

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open DotElm.Cli
open DotElm.Tests
open DotElm.Compiler.Checking

let private digest (text: string) =
    Convert.ToHexStringLower(Security.Cryptography.SHA256.HashData(Text.Encoding.UTF8.GetBytes text))

let private source (name: string) text : SourceFile = {
    Id = { Package = Project.package; Name = [ name ] }
    Path = $"src/{name}.elm"
    Text = text
}

type private Scenario = {
    Name: string
    Limit: float
    Edits: SourceFile array
    /// For each version: how many modules are checked, and every error's path, code, expected and found.
    Work: int
    Errors: (string * string * string * string) list array
}

let private scenarios =
    let leaf version = source "Leaf000" (Workload.leaf version 0)
    let root version = source "Root" (Workload.root version)
    [
        {
            Name = "private edit"
            Limit = 100.
            Edits = [| leaf Workload.Two; leaf Workload.One |]
            Work = 1
            Errors = [| []; [] |]
        }
        {
            Name = "private error"
            Limit = 100.
            Edits = [| leaf Workload.Wrong; leaf Workload.One |]
            Work = 1
            Errors = [| [ "src/Leaf000.elm", "T001", "Int", "Bool" ]; [] |]
        }
        {
            Name = "public edit"
            Limit = 500.
            Edits = [| root Workload.WithReady; root Workload.Plain |]
            Work = 100
            Errors = [| []; [] |]
        }
        {
            Name = "public errors"
            Limit = 500.
            Edits = [| root Workload.TextValue; root Workload.Plain |]
            Work = 100
            Errors = [| [ for index in 0..8 -> $"src/Branch%02d{index}.elm", "T001", "number", "String" ]; [] |]
        }
    ]

exception private Failed of string
let private fail message = raise (Failed message)

let private median (sorted: float array) = sorted[sorted.Length / 2]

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
        [|
            for sample in 0..40 do
                let text = Workload.leaf (if sample % 2 = 0 then Workload.Wrong else Workload.One) 0
                let watch = Stopwatch.StartNew()
                editor.Change(leaf, text)
                let found = editor.Hear().GetProperty "params"
                let time = watch.Elapsed.TotalMilliseconds
                if
                    found.GetProperty("diagnostics").GetArrayLength() <> 1 - sample % 2
                    || found.GetProperty("uri").GetString() <> editor.Uri leaf
                then
                    fail $"typing: {found}"
                if sample >= 10 then time
        |]
        |> Array.sort
    finally
        Directory.Delete(folder, true)

/// Before the compiler starts in its own process, so that nothing else is going on.
let private rules catalog application =
    match Rules.run catalog application with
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
    let catalog =
        match Catalogs.load Project.libraries |> DotElm.Cli.Host.run with
        | Ok catalog -> catalog
        | Error problems -> fail (Diagnostics.text problems)
    if arguments = [| "programs" |] then
        Programs.run catalog application
        0
    elif arguments.Length >= 2 && arguments[0] = "opened" then
        Opened.run catalog arguments[1]
    elif arguments.Length = 2 && arguments[0] = "folder" then
        let server, client = serve ()
        use server = server
        try
            use client = client
            Folder.run catalog arguments[1] (timed client)
        finally
            server.Kill()
    else
        let cold = Stopwatch.StartNew()
        let fresh = Session.check application catalog
        let coldTime = cold.Elapsed.TotalMilliseconds
        if not fresh.Diagnostics.IsEmpty then
            fail (String.Join("\n", (Diagnostics.text fresh.Diagnostics).Split '\n' |> Array.truncate 20))
        let provedTimes, keptTimes = rules catalog application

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

            let verify (scenario: Scenario) index (reply: JsonDocument) =
                let root = reply.RootElement
                let found =
                    Protocol.diagnostics (root.GetProperty "diagnostics")
                    |> List.map (fun item -> item.Path, item.Code, item.Expected, item.Found)
                if found <> scenario.Errors[index] then
                    fail $"{scenario.Name}: expected {scenario.Errors[index]}; found {found}"
                let work = root.GetProperty("work").GetProperty("inferred").GetArrayLength()
                if work <> scenario.Work then
                    fail $"{scenario.Name}: expected {scenario.Work} modules to be checked; found {work}"

            let results = [
                for scenario in scenarios do
                    for index in 0..1 do
                        let edit = scenario.Edits[index]
                        let _, reply = ask (request [ edit ])
                        verify scenario index reply
                        // The same errors, in full, as checking this version of everything from nothing.
                        let sources = current.Add(edit.Id, edit) |> Map.toList |> List.map snd
                        let lineAt = Diagnostics.lineAt sources
                        let expected = Diagnostics.json lineAt (Session.check sources catalog).Diagnostics
                        let actual =
                            Diagnostics.json lineAt (Protocol.diagnostics (reply.RootElement.GetProperty "diagnostics"))
                        if expected <> actual then
                            fail $"{scenario.Name}: the running compiler and a fresh check disagree."
                    let times = [|
                        for sample in 0..40 do
                            let index = sample % 2
                            let line = request [ scenario.Edits[index] ]
                            let time, reply = ask line
                            verify scenario index reply
                            reply.Dispose()
                            if sample >= 10 then time
                    |]
                    ask (request [ scenario.Edits[1] ]) |> ignore
                    scenario, Array.sort times
            ]
            let results =
                results
                @ [ { Name = "typing"; Limit = 100.; Edits = [||]; Work = 1; Errors = [||] }, typing application ]
            let reload = {
                Name = "edit to running"
                Limit = 100.
                Edits = scenarios.Head.Edits
                Work = 1
                Errors = [| []; [] |]
            }
            let reloadRoots = [
                for source in application do
                    for KeyValue(_, info) in fresh.Interfaces[source.Id].Values do
                        if info.Kind = ValueKind.Definition then
                            yield String.Join(".", source.Id.Name) + "." + info.Name.Name
                yield "Leaf000.changing"
            ]
            let buildRequest items =
                version <- version + 1L
                Protocol.build version Set.empty items "Program" None (Some reloadRoots)
            let requireLoaded (reply: JsonDocument) =
                let built = reply.RootElement.GetProperty "build"
                if not (built.GetProperty("loaded").GetBoolean()) then
                    fail $"The development image did not start: {reply.RootElement}"
            let _, initialBuild = ask (buildRequest [])
            requireLoaded initialBuild
            initialBuild.Dispose()
            let reloadTimes =
                [|
                    for sample in 0..40 do
                        let index = sample % 2
                        let time, reply = ask (buildRequest [ reload.Edits[index] ])
                        use reply = reply
                        verify reload index reply
                        requireLoaded reply
                        for stage in [ "lowered"; "compiled" ] do
                            let worked =
                                reply.RootElement.GetProperty("work").GetProperty(stage).EnumerateArray()
                                |> Seq.map _.GetString()
                                |> List.ofSeq
                            if worked <> [ "Leaf000" ] then fail $"{stage}: expected only Leaf000; found {worked}"
                        if sample >= 10 then time
                |]
                |> Array.sort
            let proofs name times = { Name = name; Limit = 1000.; Edits = [||]; Work = 0; Errors = [||] }, times
            let results = results @ [ reload, reloadTimes; proofs "1000 rules" provedTimes; proofs "again" keptTimes ]
            // Memory must settle, whatever the number of edits.
            let memory () =
                server.Refresh()
                server.WorkingSet64 / 1_000_000L
            let leaf = scenarios.Head
            let after count =
                (for index in 0 .. count - 1 do
                    (snd (ask (buildRequest [ leaf.Edits[index % 2] ]))).Dispose())
                memory ()
            let early = after 100
            let late = after 200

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
                "From nothing: %.0f in a new process, %.0f in the service. Service memory: %d MB, then %d MB after 200 more edits."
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
        run arguments
    with Failed message ->
        eprintfn "%s" message
        1
