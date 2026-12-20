module Termacy.Elm.Tests.AotClientTests

open System
open System.Diagnostics
open System.IO
open Termacy.Elm.Cli
open Termacy.Elm.Tests.Libraries
open Xunit

let private clientConfig =
#if DEBUG
    "Debug"
#else
    "Release"
#endif

let private clientExe =
    Path.Combine(root, "src/Termacy.Elm.Cli.Client/bin", clientConfig, "net10.0/linux-x64/termacy-aot-client")

let private cliDll = Path.Combine(AppContext.BaseDirectory, "termacy-elm.dll")

let private cacheDir () = "termacy-aot-cache-" + Guid.NewGuid().ToString("N")

let private removeWhenFinished folder =
    { new IDisposable with
        member _.Dispose() = if Directory.Exists folder then Directory.Delete(folder, true)
    }

let private run (exe: string) (arguments: string list) (workDir: string) (cache: string) =
    let psi = ProcessStartInfo(exe)
    psi.WorkingDirectory <- workDir
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    psi.UseShellExecute <- false
    for argument in arguments do
        psi.ArgumentList.Add argument
    for name in List.ofSeq psi.Environment.Keys do
        if name.StartsWith("DOTNET_GC", StringComparison.OrdinalIgnoreCase) then psi.Environment.Remove name |> ignore
    psi.Environment["XDG_CACHE_HOME"] <- Path.GetFullPath(cache, workDir)
    let proc = Process.Start psi
    let output = proc.StandardOutput.ReadToEnd()
    let error = proc.StandardError.ReadToEnd()
    proc.WaitForExit()
    output, error, proc.ExitCode

let private runCli arguments workDir cache = run Environment.ProcessPath (cliDll :: arguments) workDir cache
let private runClient arguments workDir cache = run clientExe arguments workDir cache

let private startServerFrom (workDir: string) (project: string) (pipe: string) : Process =
    let psi = ProcessStartInfo(Environment.ProcessPath)
    psi.WorkingDirectory <- workDir
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    psi.UseShellExecute <- false
    for argument in [ cliDll; "serve"; "--project"; project; "--pipe"; pipe ] do
        psi.ArgumentList.Add argument
    for name in List.ofSeq psi.Environment.Keys do
        if name.StartsWith("DOTNET_GC", StringComparison.OrdinalIgnoreCase) then psi.Environment.Remove name |> ignore
    let proc = Process.Start psi
    if proc.StandardOutput.ReadLine() <> "ready" then failwith "The compiler did not start."
    proc

let private startServer (project: string) (pipe: string) : Process = startServerFrom project project pipe

let private stop (server: Process) =
    if not server.HasExited then server.Kill()
    server.Dispose()

let private project () =
    let folder = Path.Combine(Path.GetTempPath(), "termacy-aot-test-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
    folder

let private write (folder: string) (name: string) (text: string) =
    File.WriteAllText(Path.Combine(folder, "src", name), text)

[<Theory>]
[<InlineData("same : a -> a\nsame value =\n    ensures result == value\n    value\n")>]
[<InlineData("wrongFirst : a -> a -> Bool\nwrongFirst left right =\n    ensures result == True\n    left == right\n")>]
let ``full prove explains ensures-only polymorphism without inventing requires`` declaration =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "Generic.elm" ("module Generic exposing (..)\n" + declaration)
    let output, error, code = runCli [ "prove"; "--full"; "--project"; folder ] folder (cacheDir ())
    Assert.Equal(1, code)
    Assert.Equal("", error)
    Assert.Contains("every possible argument type", output)
    Assert.DoesNotContain("requires", output)

[<Fact>]
let ``a compiler started where the shell turns the server collector off uses it all the same`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    let start =
        ProcessStartInfo(
            Environment.ProcessPath,
            WorkingDirectory = folder,
            RedirectStandardOutput = true,
            UseShellExecute = false
        )
    for argument in [ cliDll; "serve"; "--project"; folder; "--pipe"; $"collector {Guid.NewGuid():N}" ] do
        start.ArgumentList.Add argument
    for name in List.ofSeq start.Environment.Keys do
        if name.StartsWith("DOTNET_GC", StringComparison.OrdinalIgnoreCase) then start.Environment.Remove name |> ignore
    start.Environment["DOTNET_gcServer"] <- "0"
    start.Environment["TERMACY_KEPT"] <- "an é value"
    let server = Process.Start start
    try
        Assert.Equal("ready", server.StandardOutput.ReadLine())
        if OperatingSystem.IsLinux() then
            let environment = File.ReadAllText($"/proc/{server.Id}/environ").Split '\000'
            Assert.DoesNotContain(
                environment,
                fun item -> item.StartsWith("DOTNET_gcServer", StringComparison.OrdinalIgnoreCase)
            )
            Assert.Contains("TERMACY_KEPT=an é value", environment)
    finally
        stop server
        Directory.Delete(folder, true)

/// Runs both tools once each against a fresh server, in text and JSON, and compares byte for byte.
let private agree (folder: string) (command: string list -> string list) =
    let runOne (tool: string list -> string -> string -> (string * string * int)) (cache: string) =
        let pipe = $"aot-test-{Guid.NewGuid():N}"
        let server = startServer folder pipe
        try
            [
                for format in [ "text"; "json" ] do
                    let arguments = command [ "--format"; format ] @ [ "--project"; folder; "--pipe"; pipe ]
                    yield tool arguments folder cache
            ]
        finally
            stop server
    let cli = runOne runCli (cacheDir ())
    let client = runOne runClient (cacheDir ())
    for format, (cliOutput, cliError, cliCode), (clientOutput, clientError, clientCode) in
        List.zip3 [ "text"; "json" ] cli client do
        Assert.Equal<string>(cliOutput, clientOutput)
        Assert.Equal<string>(cliError, clientError)
        Assert.Equal(cliCode, clientCode)

[<Fact>]
let ``the AOT client answers exactly like the CLI`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "A.elm" "module A exposing (value)\nvalue : Int\nvalue = 1\n"
    try
        agree folder (fun extra -> "check" :: extra)
    finally
        Directory.Delete(folder, true)

[<Fact>]
let ``related places and odd characters are identical`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "A.elm" "module A exposing (x)\nimport B\nx = B.y\n"
    write folder "B.elm" "module B exposing (y)\nimport A\ny = A.x\n"
    write folder "Odd.elm" "module Odd exposing (s)\nimport A\ns = \"tab\there 😀\" + 1\n"
    try
        agree folder (fun extra -> "check" :: extra)
    finally
        Directory.Delete(folder, true)

[<Fact>]
let ``a removed file is removed in both`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "A.elm" "module A exposing (value)\nvalue : Int\nvalue = 1\n"
    write folder "B.elm" "module B exposing (it)\nimport A\nit = A.value\n"
    let runOne (tool: string list -> string -> string -> (string * string * int)) (cache: string) =
        let pipe = $"aot-test-{Guid.NewGuid():N}"
        let server = startServer folder pipe
        try
            let prime = tool [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; "json" ] folder cache
            Assert.Equal(0, (fun (_, _, code) -> code) prime)
            File.Delete(Path.Combine(folder, "src", "A.elm"))
            [
                for format in [ "text"; "json" ] do
                    yield tool [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; format ] folder cache
            ]
        finally
            stop server
    let cli = runOne runCli (cacheDir ())
    write folder "A.elm" "module A exposing (value)\nvalue : Int\nvalue = 1\n"
    let client = runOne runClient (cacheDir ())
    for format, (cliOutput, cliError, cliCode), (clientOutput, clientError, clientCode) in
        List.zip3 [ "text"; "json" ] cli client do
        Assert.Equal<string>(cliOutput, clientOutput)
        Assert.Equal<string>(cliError, clientError)
        Assert.Equal(cliCode, clientCode)

[<Fact>]
let ``a file outside ASCII is named the same way`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "M\u00f3dulo.elm" "module M\u00f3dulo exposing (x)\nx = 1\n"
    try
        agree folder (fun extra -> "check" :: extra)
    finally
        Directory.Delete(folder, true)

[<Fact>]
let ``an unreadable module says which path in both`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "A.elm" "module A exposing (x)\nx = 1\n"
    write folder "B.elm" "module B exposing (y)\ny = 2\n"
    let unreadable = Path.Combine(folder, "src", "B.elm")
    File.SetUnixFileMode(unreadable, UnixFileMode.None)
    try
        let runOne (tool: string list -> string -> string -> (string * string * int)) (cache: string) =
            let pipe = $"aot-test-{Guid.NewGuid():N}"
            let server = startServer folder pipe
            try
                tool [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; "text" ] folder cache
            finally
                stop server
        let cliOutput, cliError, cliCode = runOne runCli (cacheDir ())
        let clientOutput, clientError, clientCode = runOne runClient (cacheDir ())
        Assert.Equal<string>(cliOutput, clientOutput)
        Assert.Equal<string>(cliError, clientError)
        Assert.Equal(cliCode, clientCode)
    finally
        File.SetUnixFileMode(unreadable, UnixFileMode.UserRead ||| UnixFileMode.UserWrite)
        Directory.Delete(folder, true)

[<Fact>]
let ``an unknown pipe says the same thing`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "A.elm" "module A exposing (x)\nx = 1\n"
    let runOne (tool: string list -> string -> string -> (string * string * int)) (cache: string) =
        tool [ "check"; "--project"; folder; "--pipe"; "no-such-pipe"; "--format"; "text" ] folder cache
    let cliOutput, cliError, cliCode = runOne runCli (cacheDir ())
    let clientOutput, clientError, clientCode = runOne runClient (cacheDir ())
    Assert.Equal<string>(cliOutput, clientOutput)
    Assert.Equal<string>(cliError, clientError)
    Assert.Equal(cliCode, clientCode)
    Directory.Delete(folder, true)

[<Fact>]
let ``a build with a wrong main reports the same error`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "A.elm" "module A exposing (value)\nvalue : Int\nvalue = 1\n"
    let runOne (tool: string list -> string -> string -> (string * string * int)) (cache: string) =
        let pipe = $"aot-test-{Guid.NewGuid():N}"
        let server = startServer folder pipe
        try
            tool [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; "json" ] folder cache |> ignore
            tool
                [ "build"; "--project"; folder; "--pipe"; pipe; "--main"; "Missing.main"; "--format"; "text" ]
                folder
                cache
        finally
            stop server
    let cliOutput, cliError, cliCode = runOne runCli (cacheDir ())
    let clientOutput, clientError, clientCode = runOne runClient (cacheDir ())
    Assert.Equal<string>(cliOutput, clientOutput)
    Assert.Equal<string>(cliError, clientError)
    Assert.Equal(cliCode, clientCode)
    Directory.Delete(folder, true)

[<Fact>]
let ``changing elm.json changes nothing for check`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    write folder "A.elm" "module A exposing (x)\nx = 1\n"
    let elmJson = Path.Combine(folder, "elm.json")
    File.WriteAllText(
        elmJson,
        "{\"type\":\"application\",\"source-directories\":[\"src\"],\"elm-version\":\"0.19.1\",\"dependencies\":{\"direct\":{},\"indirect\":{}},\"test-dependencies\":{\"direct\":{},\"indirect\":{}}}"
    )
    let runOne (tool: string list -> string -> string -> (string * string * int)) (cache: string) =
        let pipe = $"aot-test-{Guid.NewGuid():N}"
        let server = startServer folder pipe
        try
            tool [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; "json" ] folder cache |> ignore
            File.WriteAllText(
                elmJson,
                "{\"type\":\"application\",\"source-directories\":[\"src\"],\"elm-version\":\"0.19.1\",\"dependencies\":{\"direct\":{\"elm/core\":\"1.0.5\"},\"indirect\":{}},\"test-dependencies\":{\"direct\":{},\"indirect\":{}}}"
            )
            [
                for format in [ "text"; "json" ] do
                    yield tool [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; format ] folder cache
            ]
        finally
            stop server
    let cli = runOne runCli (cacheDir ())
    let client = runOne runClient (cacheDir ())
    for format, (cliOutput, cliError, cliCode), (clientOutput, clientError, clientCode) in
        List.zip3 [ "text"; "json" ] cli client do
        Assert.Equal<string>(cliOutput, clientOutput)
        Assert.Equal<string>(cliError, clientError)
        Assert.Equal(cliCode, clientCode)

[<Fact>]
let ``the cache forgets a same-size same-time rewrite`` () =
    let folder = project ()
    use cleanup = removeWhenFinished folder
    let path = Path.Combine(folder, "src", "A.elm")
    let valid = "module A exposing (x)\nx : Int\nx = 1--\n"
    let wrong = "module A exposing (x)\nx : Int\nx = 1.0\n"
    Assert.Equal(valid.Length, wrong.Length)
    File.WriteAllText(path, valid)
    let stamp = File.GetLastWriteTimeUtc path
    let cache = cacheDir ()
    let pipe = $"aot-test-{Guid.NewGuid():N}"
    let server = startServer folder pipe
    try
        let _, _, first = runClient [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; "json" ] folder cache
        Assert.Equal(0, first)
        // Same size, same stamp, different value.
        File.WriteAllText(path, wrong)
        File.SetLastWriteTimeUtc(path, stamp)
        let clientOutput, clientError, clientCode =
            runClient [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; "text" ] folder cache
        let cliOutput, cliError, cliCode =
            runCli [ "check"; "--project"; folder; "--pipe"; pipe; "--format"; "text" ] folder cache
        Assert.Equal<string>(cliOutput, clientOutput)
        Assert.Equal<string>(cliError, clientError)
        Assert.Equal(cliCode, clientCode)
        Assert.Contains("T001", cliOutput)
    finally
        stop server
        Directory.Delete(folder, true)

[<Fact>]
let ``a client that asks for another project is refused and leaves the compiler's sources`` () =
    let parent = Path.Combine(Path.GetTempPath(), "termacy-aot-parent-" + Guid.NewGuid().ToString("N"))
    let serverFolder = Path.Combine(parent, "server")
    let otherFolder = Path.Combine(parent, "other")
    Directory.CreateDirectory(Path.Combine(serverFolder, "src")) |> ignore
    Directory.CreateDirectory(Path.Combine(otherFolder, "src")) |> ignore
    File.WriteAllText(Path.Combine(serverFolder, "src", "Server.elm"), "module Server exposing (value)\nvalue = 1\n")
    File.WriteAllText(Path.Combine(otherFolder, "src", "Other.elm"), "module Other exposing (value)\nvalue = 1\n")
    let pipe = $"aot-test-{Guid.NewGuid():N}"
    let running = startServer serverFolder pipe
    try
        let _, _, prime =
            runCli [ "check"; "--project"; serverFolder; "--pipe"; pipe; "--format"; "json" ] parent (cacheDir ())
        Assert.Equal(0, prime)
        let runOne tool =
            let output, error, code =
                tool [ "check"; "--project"; "other"; "--pipe"; pipe; "--format"; "text" ] parent (cacheDir ())
            Assert.Equal(2, code)
            Assert.Equal("", output)
            Assert.Contains("S005", error)
            Assert.Contains(Path.GetFullPath serverFolder, error)
            Assert.Contains("other", error)
        runOne runCli
        runOne runClient
        use client = new Service.Client(pipe)
        let status = client.Ask """{"protocol":1,"op":"status"}"""
        Assert.Contains("Server", status)
        Assert.DoesNotContain("Other", status)
    finally
        stop running
        Directory.Delete(parent, true)

[<Fact>]
let ``a relative project does not quietly check the server's folder`` () =
    let parent = Path.Combine(Path.GetTempPath(), "termacy-aot-parent-" + Guid.NewGuid().ToString("N"))
    let serverFolder = Path.Combine(parent, "server")
    let clientFolder = Path.Combine(parent, "client")
    Directory.CreateDirectory(Path.Combine(serverFolder, "src")) |> ignore
    Directory.CreateDirectory(Path.Combine(clientFolder, "src")) |> ignore
    File.WriteAllText(Path.Combine(serverFolder, "src", "Server.elm"), "module Server exposing (value)\nvalue = 1\n")
    File.WriteAllText(Path.Combine(clientFolder, "src", "Client.elm"), "module Client exposing (value)\nvalue = 1\n")
    let pipe = $"aot-test-{Guid.NewGuid():N}"
    let running = startServerFrom serverFolder "." pipe
    try
        let runOne tool =
            let output, error, code =
                tool [ "check"; "--project"; "."; "--pipe"; pipe; "--format"; "text" ] clientFolder (cacheDir ())
            Assert.Equal(2, code)
            Assert.Equal("", output)
            Assert.Contains(Path.GetFullPath serverFolder, error)
            Assert.Contains(Path.GetFullPath clientFolder, error)
        runOne runCli
        runOne runClient
    finally
        stop running
        Directory.Delete(parent, true)

[<Fact>]
let ``a relative project resolves in the client's folder, not the server's`` () =
    let parent = Path.Combine(Path.GetTempPath(), "termacy-aot-parent-" + Guid.NewGuid().ToString("N"))
    let otherFolder = Path.Combine(parent, "other")
    let projectFolder = Path.Combine(parent, "project")
    Directory.CreateDirectory(Path.Combine(otherFolder, "src")) |> ignore
    Directory.CreateDirectory(Path.Combine(projectFolder, "src")) |> ignore
    File.WriteAllText(Path.Combine(projectFolder, "src", "Main.elm"), "module Main exposing (value)\nvalue = 1\n")
    let pipe = $"aot-test-{Guid.NewGuid():N}"
    // The server was started from another folder but serves this project, with a trailing slash.
    let running = startServerFrom otherFolder (projectFolder + "/") pipe
    try
        let runOne tool =
            let output, error, code =
                tool [ "check"; "--project"; "."; "--pipe"; pipe; "--format"; "text" ] projectFolder (cacheDir ())
            Assert.Equal(0, code)
            Assert.Equal("", error)
            Assert.Equal("", output)
        runOne runCli
        runOne runClient
    finally
        stop running
        Directory.Delete(parent, true)
