/// Keeps a compiler running behind a named pipe, and asks one that is.
module DotElm.Cli.Service

open System
open System.IO
open System.IO.Pipes
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open Axial
open DotElm.Compiler.Checking

let private reader (stream: Stream) = new StreamReader(stream, UTF8Encoding false, false, 65536, leaveOpen = true)
let private writer (stream: Stream) =
    new StreamWriter(stream, UTF8Encoding false, 65536, leaveOpen = true, NewLine = "\n")

/// One client's requests, each answered before the next is read. A client may leave at any time: what it asked for has
/// either been done completely or not at all.
let private converse (handle: string -> string) turn (connection: NamedPipeServerStream) : Flow<unit, Never, unit> =
    let input, output = reader connection, writer connection
    flow {
        let more = ref true
        while more.Value do
            match! Flow.attemptTask (fun stop -> input.ReadLineAsync(stop).AsTask()) with
            | null -> more.Value <- false
            | line ->
                let! reply = Semaphore.withPermit turn (Flow.fromBlocking (fun _ -> handle line))
                do!
                    Flow.attemptTask (fun stop -> task {
                        do! output.WriteLineAsync(reply.AsMemory(), stop)
                        do! output.FlushAsync stop
                    })
    }
    |> Flow.recover (fun _ -> Flow.succeed ())

/// Serves every client that connects, until it is stopped. Requests are answered one at a time, whoever sends them.
let serve (pipe: string) (start: Protocol.State) (ready: unit -> unit) : Flow<unit, Never, unit> =
    let state = ref start
    let dispose (it: IDisposable) = Flow.sync it.Dispose
    let handle line =
        let before = state.Value.Loaded
        let next, reply = Protocol.handle state.Value line
        state.Value <- next
        match before, next.Loaded with
        | Some previous, Some current when not (obj.ReferenceEquals(previous, current)) ->
            (previous :> IDisposable).Dispose()
        | _ -> ()
        reply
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
    let connect (waiting: NamedPipeServerStream) =
        Flow.attemptTask (fun stop -> task {
            do! waiting.WaitForConnectionAsync stop
            return true
        })
        |> Flow.recover (fun _ -> Flow.succeed false)
        |> Flow.onInterrupt (dispose waiting)
    flow {
        let! turn = Semaphore.make 1
        let waiting = ref (create ())
        ready ()
        while true do
            let! connected = connect waiting.Value
            let client = waiting.Value
            // The next pipe is there before this client is answered, so that another client always finds one.
            waiting.Value <- create ()
            let answers = if connected then converse handle turn client else Flow.succeed ()
            let! _ = answers |> Flow.ensuring (dispose client) |> Flow.fork
            ()
    }
    |> Flow.scoped
    |> Flow.ensuring (Flow.sync (fun () -> state.Value.Loaded |> Option.iter (fun it -> (it :> IDisposable).Dispose())))

/// A connection to a running compiler.
type Client(pipe: string) =
    let connection = new NamedPipeClientStream(".", pipe, PipeDirection.InOut, PipeOptions.CurrentUserOnly)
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
            [
                for item in root.GetProperty("sources").EnumerateArray() do
                    {
                        Package = item.GetProperty("package").GetString()
                        Name = item.GetProperty("module").GetString().Split '.' |> List.ofArray
                    }
            ]
            |> Set.ofList
        let reply = client.Ask(make (root.GetProperty("version").GetInt64() + 1L) had sources)
        // Another client got in between the two questions, so ask again what it left. Each time, some client was answered.
        if remaining > 0 && reply.Contains "\"requestError\":{\"code\":\"S003\"" then attempt (remaining - 1) else reply
    attempt 100

let check client sources = synchronize Protocol.edit client sources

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

let checkProject (client: Client) (project: string) = client.Ask(projectRequest "check" project [])

let buildProject (client: Client) (project: string) (name: string) (main: string option) =
    let main =
        match main with
        | Some main -> JsonValue.Create main :> JsonNode
        | None -> null
    client.Ask(projectRequest "buildProject" project [ "name", JsonValue.Create name; "main", main; "roots", null ])
