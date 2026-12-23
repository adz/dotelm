/// Keeps a compiler running behind a named pipe, and asks one that is.
module DotElm.Cli.Service

open System
open System.IO
open System.Text.Json
open System.Text.Json.Nodes
open Axial
open Axial.Network
open DotElm.Compiler.Checking

/// A request can hold every source of a project, so only what one text can hold limits it.
let private longest = Int32.MaxValue

/// Clients that are answered at once. Another one waits until one of them leaves.
let private mostClients = 100

/// One client's requests, each answered before the next is read. A client may leave at any time: what it asked for has
/// either been done completely or not at all.
let private converse (handle: string -> string) turn (connection: Connection) : Flow<'env, Never, unit> =
    flow {
        let more = ref true
        while more.Value do
            match! Network.readLine longest connection with
            | None -> more.Value <- false
            | Some line ->
                let! reply = Semaphore.withPermit turn (Flow.fromBlocking (fun _ -> handle line))
                do! Network.writeLine reply connection
    }
    |> Flow.recover (fun _ -> Flow.succeed ())

/// Serves every client that connects, until it is stopped. Requests are answered one at a time, whoever sends them.
let serve
    (pipe: string)
    (start: Protocol.State)
    (ready: unit -> unit)
    : Flow<'env, NetworkError, unit> when 'env :> IHasNetwork =
    let state = ref start
    let handle line =
        let before = state.Value.Loaded
        let next, reply = Protocol.handle state.Value line
        state.Value <- next
        match before, next.Loaded with
        | Some previous, Some current when not (obj.ReferenceEquals(previous, current)) ->
            (previous :> IDisposable).Dispose()
        | _ -> ()
        reply
    flow {
        let! turn = Semaphore.make 1
        let! listener = Network.listen (Network.local pipe)
        ready ()
        do! Network.serve mostClients (converse handle turn) listener
    }
    |> Flow.scoped
    |> Flow.ensuring (Flow.sync (fun () -> state.Value.Loaded |> Option.iter (fun it -> (it :> IDisposable).Dispose())))

/// Connects to a running compiler for as long as the work takes. One that is still starting gets a few seconds.
let connected (pipe: string) (work: Connection -> Flow<'env, NetworkError, 'value>) =
    let again = Schedule.spaced (TimeSpan.FromMilliseconds 100.) |> Schedule.intersect (Schedule.recurs 4)
    Network.connect (Network.local pipe) |> Flow.retry again |> Flow.bind work |> Flow.scoped

/// Sends one line and waits for the line that answers it.
let ask (line: string) (connection: Connection) : Flow<'env, NetworkError, string> = flow {
    do! Network.writeLine line connection
    match! Network.readLine longest connection with
    | Some reply -> return reply
    | None -> return! Flow.fail (NetworkError.ConnectionLost "the compiler closed it")
}

/// Brings a running compiler up to date with these sources and gives its whole reply.
let check (sources: SourceFile list) (connection: Connection) : Flow<'env, NetworkError, string> =
    let rec attempt remaining = flow {
        let! answer = ask """{"protocol":1,"op":"status"}""" connection
        let version, had =
            use status = JsonDocument.Parse answer
            let root = status.RootElement
            let had = [
                for item in root.GetProperty("sources").EnumerateArray() do
                    {
                        Package = item.GetProperty("package").GetString()
                        Name = item.GetProperty("module").GetString().Split '.' |> List.ofArray
                    }
            ]
            root.GetProperty("version").GetInt64(), Set.ofList had
        let! reply = ask (Protocol.edit (version + 1L) had sources) connection
        // Another client got in between the two questions, so ask again what it left. Each time, some client was answered.
        if remaining > 0 && reply.Contains "\"requestError\":{\"code\":\"S003\"" then
            return! attempt (remaining - 1)
        else
            return reply
    }
    attempt 100

/// Asks the running compiler to check a project's files as they are on disk, and to write the finished text itself.
let private projectRequest (op: string) (project: string) (fields: (string * JsonNode) list) =
    let made = JsonObject()
    made["protocol"] <- JsonValue.Create 1
    made["op"] <- JsonValue.Create op
    made["project"] <- JsonValue.Create(Path.GetFullPath project)
    for name, value in fields do
        made.Add(name, value)
    made.ToJsonString()

let checkProject (project: string) (connection: Connection) = ask (projectRequest "check" project []) connection

let buildProject (project: string) (name: string) (main: string option) (connection: Connection) =
    let main =
        match main with
        | Some main -> JsonValue.Create main :> JsonNode
        | None -> null
    ask
        (projectRequest "buildProject" project [ "name", JsonValue.Create name; "main", main; "roots", null ])
        connection
