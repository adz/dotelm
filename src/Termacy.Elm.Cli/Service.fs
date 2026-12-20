/// Keeps a compiler running behind a named pipe, and asks one that is.
module Termacy.Elm.Cli.Service

open System
open System.IO
open System.IO.Pipes
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading
open System.Threading.Tasks
open Termacy.Elm.Compiler.Checking

let private reader (stream: Stream) =
    new StreamReader(stream, UTF8Encoding false, false, 65536, leaveOpen = true)

let private writer (stream: Stream) =
    new StreamWriter(stream, UTF8Encoding false, 65536, leaveOpen = true, NewLine = "\n")

/// Serves every client that connects until cancelled. Requests are answered one at a time, whoever sends them.
let serve (pipe: string) (start: Protocol.State) (ready: unit -> unit) (stop: CancellationToken) : Task =
    task {
        let mutable state = start
        let gate = obj ()

        let converse (connection: NamedPipeServerStream) : Task =
            task {
                use connection = connection
                use input = reader connection
                use output = writer connection

                try
                    let mutable more = true

                    while more do
                        match! input.ReadLineAsync stop with
                        | null -> more <- false
                        | line ->
                            let reply =
                                lock gate (fun () ->
                                    let next, reply = Protocol.handle state line

                                    match state.Loaded, next.Loaded with
                                    | Some previous, Some current when not (obj.ReferenceEquals(previous, current)) ->
                                        (previous :> IDisposable).Dispose()
                                    | _ -> ()

                                    state <- next
                                    reply)

                            do! output.WriteLineAsync(reply.AsMemory(), stop)
                            do! output.FlushAsync stop
                // A client may leave at any time. What it asked for has either been done completely or not at all.
                with
                | :? IOException
                | :? OperationCanceledException -> ()
            }

        let create () =
            new NamedPipeServerStream(
                pipe,
                PipeDirection.InOut,
                NamedPipeServerStream.MaxAllowedServerInstances,
                PipeTransmissionMode.Byte,
                PipeOptions.Asynchronous ||| PipeOptions.CurrentUserOnly,
                65536,
                65536
            )

        let mutable waiting = create ()
        ready ()

        try
            while not stop.IsCancellationRequested do
                do! waiting.WaitForConnectionAsync stop
                let connected = waiting
                waiting <- create ()
                converse connected |> ignore
        with :? OperationCanceledException ->
            ()

        waiting.Dispose()
        lock gate (fun () -> state.Loaded |> Option.iter (fun loaded -> (loaded :> IDisposable).Dispose()))
    }

/// A connection to a running compiler.
type Client(pipe: string) =
    let connection =
        new NamedPipeClientStream(".", pipe, PipeDirection.InOut, PipeOptions.CurrentUserOnly)

    do connection.Connect 5000
    let input, output = reader connection, writer connection

    /// Sends one line and waits for the line that answers it.
    member _.Ask(line: string) : string =
        output.WriteLine line
        output.Flush()

        match input.ReadLine() with
        | null -> raise (IOException "The compiler closed the connection.")
        | reply -> reply

    interface IDisposable with
        member _.Dispose() =
            input.Dispose()
            connection.Dispose()

/// Brings a running compiler up to date with these sources and returns its whole reply.
let private synchronize make (client: Client) (sources: SourceFile list) : string =
    let rec attempt remaining =
        use status = JsonDocument.Parse(client.Ask """{"protocol":1,"op":"status"}""")
        let root = status.RootElement

        let had =
            [ for item in root.GetProperty("sources").EnumerateArray() do
                  { Package = item.GetProperty("package").GetString()
                    Name = item.GetProperty("module").GetString().Split '.' |> List.ofArray } ]
            |> Set.ofList

        let reply =
            client.Ask(make (root.GetProperty("version").GetInt64() + 1L) had sources)
        // Another client got in between the two questions, so ask again what it left. Each time, some client was answered.
        if remaining > 0 && reply.Contains "\"requestError\":{\"code\":\"S003\"" then
            attempt (remaining - 1)
        else
            reply

    attempt 100

let check client sources =
    synchronize Protocol.edit client sources

let build client sources name main =
    synchronize (fun version had sources -> Protocol.build version had sources name main None) client sources

/// Asks the running compiler to check a project's files as they are on disk, and to write the finished text itself.
let private projectRequest (op: string) (project: string) (fields: (string * JsonNode) list) =
    let made = JsonObject()
    made["protocol"] <- JsonValue.Create 1
    made["op"] <- JsonValue.Create op
    made["project"] <- JsonValue.Create(Path.GetFullPath project)

    for name, value in fields do
        made.Add(name, value)

    made.ToJsonString()

let checkProject (client: Client) (project: string) =
    client.Ask(projectRequest "check" project [])

let buildProject (client: Client) (project: string) (name: string) (main: string option) =
    let main =
        match main with
        | Some main -> JsonValue.Create main :> JsonNode
        | None -> null

    client.Ask(projectRequest "buildProject" project [ "name", JsonValue.Create name; "main", main; "roots", null ])
