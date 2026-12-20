/// An editor, as a language server sees one.
module Termacy.Elm.Speed.Editor

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text
open System.Text.Json
open System.Threading

/// The compiler's command line in a process of its own, with the settings it ships with.
let start (arguments: string list) =
    let start =
        ProcessStartInfo(
            Environment.ProcessPath,
            RedirectStandardOutput = true,
            RedirectStandardInput = true,
            RedirectStandardError = true
        )

    if Path.GetFileNameWithoutExtension Environment.ProcessPath = "dotnet" then
        start.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "termacy-elm.dll"))
    else
        start.FileName <- Path.Combine(AppContext.BaseDirectory, "termacy-elm")

    for argument in arguments do
        start.ArgumentList.Add argument

    for name in List.ofSeq start.Environment.Keys do
        if name.StartsWith("DOTNET_GC", StringComparison.OrdinalIgnoreCase) then
            start.Environment.Remove name |> ignore

    Process.Start start

type Editor(folder: string, arguments: string list) =
    let server = start ("language-server" :: arguments)
    let problems = server.StandardError.ReadToEndAsync()

    let input, output =
        server.StandardOutput.BaseStream, server.StandardInput.BaseStream

    let mutable next = 0
    let heard = Queue<JsonElement>()

    let send (message: string) =
        let body = Encoding.UTF8.GetBytes message
        output.Write(Encoding.ASCII.GetBytes $"Content-Length: {body.Length}\r\n\r\n")
        output.Write body
        output.Flush()

    /// Read on a thread of its own, so that waiting here keeps none from the rest of the process.
    let arrived = new BlockingCollection<Result<JsonElement, exn>>()

    let listen () =
        try
            while true do
                let header = StringBuilder()

                while not (header.ToString().EndsWith "\r\n\r\n") do
                    match input.ReadByte() with
                    | -1 -> raise (EndOfStreamException "The server stopped.")
                    | found -> header.Append(char found) |> ignore

                let body = Array.zeroCreate<byte> (int (header.ToString().Substring(15).Trim()))
                input.ReadExactly body
                use document = JsonDocument.Parse body
                arrived.Add(Ok(document.RootElement.Clone()))
        with problem ->
            arrived.Add(Error problem)

    do Thread(listen, IsBackground = true).Start()

    let receive () : JsonElement =
        let mutable found = Unchecked.defaultof<_>

        if not (arrived.TryTake(&found, 60_000)) then
            failwith "The server did not answer."

        match found with
        | Ok message -> message
        | Error problem -> raise problem

    let json (value: obj) = JsonSerializer.Serialize value

    member _.Uri(file: string) =
        Uri(Path.Combine(folder, file)).AbsoluteUri

    member _.Notify(method: string, parameters: obj) =
        send $"""{{"jsonrpc":"2.0","method":{json method},"params":{json parameters}}}"""

    member _.Post(method: string, parameters: obj) =
        next <- next + 1
        send $"""{{"jsonrpc":"2.0","id":{next},"method":{json method},"params":{json parameters}}}"""
        next

    /// The reply to a request. What the server says before it is kept.
    member _.Reply(id: int) : JsonElement =
        let mutable found = ValueNone

        while found.IsNone do
            let message = receive ()

            match message.TryGetProperty "id", message.TryGetProperty "method" with
            | (true, other), (false, _) when other.GetInt32() = id -> found <- ValueSome message
            | _ -> heard.Enqueue message

        found.Value

    member this.Ask(method, parameters) : JsonElement =
        let reply = this.Reply(this.Post(method, parameters))

        match reply.TryGetProperty "error" with
        | true, error -> failwith (error.GetRawText())
        | _ -> reply.GetProperty "result"

    /// What the server said of its own accord, oldest first, waiting if there is nothing yet.
    member _.Hear() : JsonElement =
        if heard.Count > 0 then heard.Dequeue() else receive ()

    member _.Heard = heard.Count

    member this.Open(file: string, text: string) =
        this.Notify(
            "textDocument/didOpen",
            {| textDocument =
                {| uri = this.Uri file
                   languageId = "elm"
                   version = 1
                   text = text |} |}
        )

    member this.Change(file: string, text: string) =
        this.Notify(
            "textDocument/didChange",
            {| textDocument = {| uri = this.Uri file; version = 2 |}
               contentChanges = [| {| text = text |} |] |}
        )

    /// Says goodbye, and gives the exit code and what the server complained of.
    member this.Leave() =
        this.Ask("shutdown", null) |> ignore
        this.Notify("exit", null)

        if not (server.WaitForExit 10_000) then
            failwith "The server did not stop."

        server.ExitCode, problems.Result

    interface IDisposable with
        member _.Dispose() =
            if not server.HasExited then
                server.Kill()

            server.Dispose()
