/// How `dotelm language-server` ends, and that a message without sense does not end it.
module DotElm.Tests.EditorEndingTests

open System
open System.Diagnostics
open System.IO
open System.Text
open Xunit

let private initialize = """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"""
let private shutdown = """{"jsonrpc":"2.0","id":2,"method":"shutdown"}"""
let private leave = """{"jsonrpc":"2.0","method":"exit"}"""

/// Sends the messages, and leaves the input open as an editor may. Gives the exit code and what was answered.
let private converse (messages: string list) =
    let project = Directory.CreateTempSubdirectory "dotelm-editor-"
    try
        Directory.CreateDirectory(Path.Combine(project.FullName, "src")) |> ignore
        let start =
            ProcessStartInfo(
                "dotnet",
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true
            )
        let tool = Path.Combine(AppContext.BaseDirectory, "dotelm.dll")
        for argument in [ tool; "language-server"; "--project"; project.FullName ] do
            start.ArgumentList.Add argument
        use running = Process.Start start
        let output, errors = running.StandardOutput.ReadToEndAsync(), running.StandardError.ReadToEndAsync()
        let input = running.StandardInput.BaseStream
        for message in messages do
            let body = Encoding.UTF8.GetBytes message
            input.Write(Encoding.ASCII.GetBytes $"Content-Length: {body.Length}\r\n\r\n")
            input.Write body
        input.Flush()
        if not (running.WaitForExit 60_000) then
            running.Kill true
            failwith $"It did not end.\n{errors.Result}"
        running.ExitCode, output.Result
    finally
        project.Delete true

[<Fact>]
let ``an editor that says goodbye is left, although its input stays open`` () =
    let code, output = converse [ initialize; shutdown; leave ]
    Assert.Equal(0, code)
    Assert.Contains("\"capabilities\"", output)

[<Fact>]
let ``leaving without a goodbye is told by the exit code`` () = Assert.Equal(1, fst (converse [ initialize; leave ]))

[<Theory>]
[<InlineData("""{"jsonrpc":"2.0","method":"$/cancelRequest"}""")>]
[<InlineData("""{"jsonrpc":"2.0","method":"$/cancelRequest","params":7}""")>]
[<InlineData("""{"jsonrpc":"2.0","id":5,"method":7}""")>]
[<InlineData("""[1]""")>]
[<InlineData("""null""")>]
let ``a message that means nothing is passed over`` (message: string) =
    let code, output = converse [ initialize; message; shutdown; leave ]
    Assert.Equal(0, code)
    Assert.Contains("\"id\":2", output)

[<Theory>]
[<InlineData("not json")>]
[<InlineData("")>]
let ``what comes after something unreadable cannot be trusted, so it ends`` (message: string) =
    Assert.Equal(1, fst (converse [ initialize; message ]))
