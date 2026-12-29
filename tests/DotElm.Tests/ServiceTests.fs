module DotElm.Tests.ServiceTests

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open System.Threading
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit

let private none: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = false
}

let private start () =
    match Protocol.start "/tmp/dotelm-service-tests" none with
    | Ok state -> state
    | Error problems -> failwith (Diagnostics.text problems)
let private file name text : SourceFile = {
    Id = { Package = "app"; Name = [ name ] }
    Path = $"src/{name}.elm"
    Text = text
}
let private errorsOf (reply: string) =
    use document = JsonDocument.Parse reply
    Protocol.diagnostics (document.RootElement.GetProperty "diagnostics")

/// The blocks of JSON in a document, each on one line: what is outside its strings loses its spaces.
let private jsonBlocks (text: string) =
    let compact block = System.Text.RegularExpressions.Regex.Replace(block, "(\"(?:\\\\.|[^\"\\\\])*\")|\\s+", "$1")
    text.Split("```json\n") |> Array.skip 1 |> Array.map (fun rest -> compact (rest.Substring(0, rest.IndexOf "```")))

[<Fact>]
let ``the documented conversation is what happens`` () =
    let blocks = jsonBlocks (File.ReadAllText(Path.Combine(root, "dev-docs/protocol.md")))
    Assert.True(blocks.Length >= 12, "The document must have at least six requests, each with its reply.")
    Assert.Equal(0, blocks.Length % 2)
    let asked = blocks |> Array.indexed |> Array.filter (fun (index, _) -> index % 2 = 0) |> Array.map snd
    let answered = blocks |> Array.indexed |> Array.filter (fun (index, _) -> index % 2 = 1) |> Array.map snd
    (start (), Array.zip asked answered)
    ||> Array.fold (fun state (request, expected) ->
        let next, reply = Protocol.handle state request
        Assert.Equal(expected, reply)
        next)
    |> ignore

[<Fact>]
let ``a service build checks compiles and starts the replacement before replying`` () =
    let a number = file "A" $"module A exposing (value)\nvalue : Int\nvalue = {number}\n"
    let b = file "B" "module B exposing (it)\nimport A\nit = A.value + 4\n"
    let state, reply = Protocol.handle (start ()) (Protocol.build 1L Set.empty [ a 1; b ] "Program" None None)
    use document = JsonDocument.Parse reply
    Assert.True(document.RootElement.GetProperty("build").GetProperty("loaded").GetBoolean())
    let value (state: Protocol.State) =
        state.Loaded.Value.Assembly.GetType("B").GetProperty("it").GetValue(null) :?> int64
    Assert.Equal(5L, value state)
    let next, reply = Protocol.handle state (Protocol.build 2L Set.empty [ a 2; b ] "Program" None None)
    use document = JsonDocument.Parse reply
    Assert.True(document.RootElement.GetProperty("build").GetProperty("loaded").GetBoolean())
    Assert.Equal(6L, value next)
    let broken = { a 2 with Text = "module A exposing (value)\nvalue : Int\nvalue = True\n" }
    let blocked, reply = Protocol.handle next (Protocol.build 3L Set.empty [ broken; b ] "Program" None None)
    use document = JsonDocument.Parse reply
    Assert.False(document.RootElement.GetProperty("build").GetProperty("loaded").GetBoolean())
    Assert.Same(next.Loaded.Value, blocked.Loaded.Value)
    Assert.Equal(6L, value blocked)
    let failing = { b with Text = "module B exposing (it)\nit : Int\nit = modBy 0 1\n" }
    let stopped, reply = Protocol.handle blocked (Protocol.build 4L Set.empty [ a 2; failing ] "Program" None None)
    use document = JsonDocument.Parse reply
    Assert.False(document.RootElement.GetProperty("build").GetProperty("loaded").GetBoolean())
    Assert.Contains("F002", reply)
    Assert.Same(blocked.Loaded.Value, stopped.Loaded.Value)
    (stopped.Loaded.Value :> IDisposable).Dispose()

/// Written out in full, the type of the last of these records has 2 to the power 12 records in it.
[<Fact>]
let ``types are told in short however deep their records go`` () =
    let record number =
        let inside = if number = 0 then "Int" else $"R{number - 1}"
        $"type alias R{number} =\n    {{ left : {inside}, right : {inside} }}\n"
    let text =
        "module A exposing (..)\n"
        + String.concat "" (List.map record [ 0..12 ])
        + "signed :\n    R12\n    -> R12\nsigned it =\n    it\n"
        + "unsigned it =\n    signed it\n"
    let _, reply = Protocol.handle (start ()) (Protocol.edit 1L Set.empty [ file "A" text ])
    use document = JsonDocument.Parse reply
    let types = [ for item in document.RootElement.GetProperty("types").EnumerateArray() -> item.GetString() ]
    Assert.Equal(2, types.Length)
    Assert.Contains("A.signed : R12 -> R12", types)
    Assert.InRange(types[1].Length, 100, 1000)
    Assert.Contains("{ left : { … }, right : { … } }", types[1])

[<Fact>]
let ``a refused request changes nothing`` () =
    let good = file "A" "module A exposing (..)\nx = 1\n"
    let state, _ = Protocol.handle (start ()) (Protocol.edit 1L Set.empty [ good ])
    let edit edits = $"""{{"protocol":1,"op":"edit","version":2,"reloadCatalog":false,"edits":[{edits}]}}"""
    let replace = """{"op":"replace","package":"app","module":"A","path":"src/A.elm","text":""}"""
    let invalid, unsupported, stale =
        ("S001", "Invalid JSON."), ("S002", "Unsupported protocol version."), ("S003", "Stale version.")
    let requests = [
        "", invalid
        "{", invalid
        "[]", invalid
        "{}", invalid
        "{} {}", invalid
        """{"protocol":"1","op":"status"}""", invalid
        """{"protocol":2,"op":"status"}""", unsupported
        """{"protocol":1.5,"op":"status"}""", unsupported
        """{"protocol":1}""", invalid
        """{"protocol":1,"op":"stop"}""", invalid
        (edit replace).Replace("\"version\":2", "\"version\":1"), stale
        (edit replace).Replace("\"version\":2", "\"version\":3"), stale
        (edit replace).Replace("\"reloadCatalog\":false,", ""), invalid
        // Everything before the mistake is valid, and must not be kept.
        edit (replace + ",1"), invalid
        edit (replace + """,{"op":"rename"}"""), invalid
        edit (replace + "," + replace.Replace("\"app\"", "\"elm/core@1.0.5\"")), invalid
        edit (replace + "," + replace.Replace("\"text\":\"\"", "\"text\":null")), invalid
        edit (replace + "," + replace.Replace("\"text\":\"\"", "\"text\":\"\\ud800\"")), invalid
    ]
    for request, (code, message) in requests do
        let after, reply = Protocol.handle state request
        Assert.Equal($"""{{"protocol":1,"requestError":{{"code":"{code}","message":"{message}"}}}}""", reply)
        Assert.Same(state, after)
    let _, reply =
        Protocol.handle
            state
            (edit (replace.Replace("\"text\":\"\"", "\"text\":\"module A exposing (..)\\nx = 'a'\\n\"")))
    Assert.Contains("\"types\":[\"A.x : Char\"]", reply)

[<Fact>]
let ``libraries that no longer load are refused, and the old ones stay`` () =
    let point = { Offset = 0; Line = 1; Column = 1 }
    let problem: Diagnostic = {
        Id = ""
        Code = "S004"
        Path = ""
        Range = { Start = point; End = point }
        Expected = ""
        Found = "the libraries do not load"
        Hint = ""
        Related = []
    }
    let state =
        match Protocol.startWith "/tmp/dotelm-service-tests" none (fun () -> Error [ problem ]) with
        | Ok state -> state
        | Error _ -> failwith "the libraries do not load"
    let reload =
        (Protocol.edit 1L Set.empty [ file "A" "module A exposing (..)\nimport Url\nx = 1\n" ])
            .Replace("\"reloadCatalog\":false", "\"reloadCatalog\":true")
    let after, reply = Protocol.handle state reload
    Assert.Same(state, after)
    Assert.Contains("\"code\":\"S004\"", reply)
    let next, reply = Protocol.handle state (Protocol.edit 1L Set.empty [ file "A" "module A exposing (..)\nx = 1\n" ])
    Assert.Equal(1L, next.Version)
    Assert.DoesNotContain("requestError", reply)

/// Serves in the background, and comes back once it listens. A client waits one second for a server, and on a busy
/// machine it can take longer to start.
let private served pipe stop =
    let listening = new ManualResetEventSlim()
    let serving =
        Tasks.Task.Run(fun () ->
            (Service.serve pipe (start ()) listening.Set).RunSynchronously(Host.live, stop) |> ignore)
    Assert.True(listening.Wait 30000, "the service did not start")
    serving

[<Fact>]
let ``clients that ask at once each get the answer to their own sources`` () =
    let pipe = $"dotelm-tests-{Guid.NewGuid():N}"
    use stop = new CancellationTokenSource()
    let serving = served pipe stop.Token
    // Each has one module of its own and its own idea of the one they share.
    let sources index round = [
        file "Shared" $"module Shared exposing (..)\nvalue = ( {index}, {round}, () )\n"
        file
            $"Only{index}"
            ($"module Only{index} exposing (..)\nimport Shared\nbad : String\nbad = Shared.value\n"
             + $"{String('\n', round)}worse = 'a' + {index}\n")
    ]
    let work index () =
        for round in 1..5 do
            let mine = sources index round
            let texts = [ for source in mine -> source.Path, source.Text ]
            let expected =
                match Native.said "/tmp/dotelm-service-tests" none Project.Part.Program texts "check" |> Host.run with
                | Ok reply -> Told.read reply
                | Error problem -> failwith problem
            let actual =
                Service.connected pipe (Service.check mine)
                |> Host.run
                |> Result.defaultWith (fun problem -> failwith (problem.ToString()))
                |> errorsOf
            Assert.Equal<Diagnostic list>(expected, actual)
    [| for index in 1..4 -> Tasks.Task.Run(work index) |] |> Tasks.Task.WaitAll
    // Of several edits made from the same version, exactly one is taken.
    let clients = [| for _ in 1..4 -> new PipeClient.Client(pipe) |]
    use together = new Barrier(clients.Length)
    let mutable version =
        JsonDocument
            .Parse(clients[0].Ask """{"protocol":1,"op":"status"}""")
            .RootElement.GetProperty("version")
            .GetInt64()
    for round in 1..10 do
        version <- version + 1L
        let request = Protocol.edit version Set.empty (sources 1 round)
        let replies =
            clients
            |> Array.map (fun client ->
                Tasks.Task.Run(fun () ->
                    together.SignalAndWait()
                    client.Ask request))
            |> Tasks.Task.WhenAll
        Assert.Equal(clients.Length - 1, replies.Result |> Array.filter _.Contains("Stale version.") |> Array.length)
    for client in clients do
        (client :> IDisposable).Dispose()
    // One that leaves in the middle of a line does not disturb the others.
    (use leaver = new IO.Pipes.NamedPipeClientStream(".", pipe, IO.Pipes.PipeDirection.InOut)
     leaver.Connect 5000
     leaver.Write("{\"protocol\":1,"B))
    work 1 ()
    // A client that is still there does not keep it from stopping.
    use _idle = new PipeClient.Client(pipe)
    stop.Cancel()
    Assert.True(serving.Wait(TimeSpan.FromSeconds 20.))

let private command arguments =
    let start = ProcessStartInfo("dotnet", RedirectStandardOutput = true, RedirectStandardError = true)
    for argument in Path.Combine(AppContext.BaseDirectory, "dotelm.dll") :: arguments do
        start.ArgumentList.Add argument
    Process.Start start
let private run arguments =
    use running = command arguments
    let output, errors = running.StandardOutput.ReadToEndAsync(), running.StandardError.ReadToEndAsync()
    running.WaitForExit()
    running.ExitCode, output.Result, errors.Result

[<Fact>]
let ``the command says the same with a running compiler as without one`` () =
    let project = Directory.CreateTempSubdirectory "dotelm-"
    let pipe = $"dotelm-tests-{Guid.NewGuid():N}"
    let write name (text: string) =
        let path = Path.Combine(project.FullName, "src", name)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, text)
    use server = command [ "serve"; "--project"; project.FullName; "--pipe"; pipe ]
    try
        write "Main.elm" "module Main exposing (..)\nimport Data.Part as Part\nname : String\nname = Part.size\n"
        write "Data/Part.elm" "module Data.Part exposing (..)\nsize = 1.5\n"
        Assert.Equal("ready", server.StandardOutput.ReadLine())
        let ask how format = run ([ "check"; "--project"; project.FullName; "--format"; format ] @ how)
        let both format =
            let fresh = Tasks.Task.Run(fun () -> ask [ "--fresh" ] format)
            let running = ask [ "--pipe"; pipe ] format
            Assert.Equal(fresh.Result, running)
            running
        let code, text, errors = both "text"
        Assert.Equal((1, ""), (code, errors))
        Assert.StartsWith("src/Main.elm:4:8: T001: expected String", text)
        let code, json, _ = both "json"
        Assert.Equal(1, code)
        Assert.Equal("T001", (errorsOf json).Head.Code)
        File.Delete(Path.Combine(project.FullName, "src/Data/Part.elm"))
        write "Main.elm" "module Main exposing (..)\nname = \"\"\n"
        Assert.Equal((0, "{\"version\":1,\"diagnostics\":[]}\n", ""), both "json")
        let code, _, errors = run [ "check"; "--project"; project.FullName; "--pipe"; pipe + "-other" ]
        Assert.Equal(2, code)
        Assert.StartsWith("No compiler is running", errors)
    finally
        server.Kill()
        project.Delete true

[<Fact>]
let ``a check for another project is refused and changes nothing`` () =
    let state = start ()
    let after, reply = Protocol.handle state """{"protocol":1,"op":"check","project":"/tmp/some-other-project"}"""
    Assert.Same(state, after)
    Assert.Contains("\"code\":\"S005\"", reply)
    Assert.Contains("/tmp/dotelm-service-tests", reply)
    Assert.Contains("/tmp/some-other-project", reply)

[<Fact>]
let ``a relative project is refused`` () =
    let state = start ()
    let after, reply = Protocol.handle state """{"protocol":1,"op":"check","project":"src"}"""
    Assert.Same(state, after)
    Assert.Contains("\"code\":\"S005\"", reply)
    Assert.Contains("full path", reply)

[<Fact>]
let ``a trailing slash does not make another project`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-project-"
    Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
    File.WriteAllText(Path.Combine(folder.FullName, "src", "A.elm"), "module A exposing (x)\nx = 1\n")
    let state =
        match Protocol.start (folder.FullName + "/") none with
        | Ok state -> state
        | Error _ -> failwith "the libraries do not load"
    let _, reply = Protocol.handle state $"""{{"protocol":1,"op":"check","project":"{folder.FullName}"}}"""
    Assert.DoesNotContain("requestError", reply)
    Assert.Contains("\"version\":1", reply)
    Directory.Delete(folder.FullName, true)
