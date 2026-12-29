namespace DotElm.Connection

open System
open System.Collections.Concurrent
open Axial
open Axial.Network
open DotElm
open DotElm.Core

/// Sends a request to a host and port, and gives what `meaning` makes of the bytes that come back.
type IKept =
    abstract Ask:
        host: string *
        port: int *
        patience: TimeSpan *
        request: byte array *
        meaning: (byte array -> Microsoft.FSharp.Core.Result<'A, string> option) ->
            Flow<World, string, 'A>

/// The work that belongs to one connection. It lives on its own, and not only as long as the task that first needed it.
type private Life = { Stop: Deferred<Axial.Never, unit>; Over: Deferred<exn, Exit<unit, Axial.Never>> }

type private Living = {
    Connection: Connection
    /// What arrives, in order. `None` when no more will come.
    Bytes: Queue<byte array option>
    Life: Life
}

module private Living =
    /// Reads all the time, so that it is known at once when the other side closes, or sends what nobody asked for.
    let rec private reading connection bytes : Flow<unit, Axial.Never, unit> =
        Network.receive connection
        |> Flow.recover (fun _ -> Flow.succeed None)
        |> Flow.bind (fun some ->
            Queue.offer some bytes
            |> Flow.bind (fun _ -> if some.IsSome then reading connection bytes else Flow.succeed ()))

    /// Connects, tells `opened`, and reads until it is over.
    let private living (network: INetwork) host port bytes opened : Flow<unit, Axial.Never, unit> =
        flow {
            let! connection = network.Connect(Network.tcp host port)
            let! _ = Deferred.succeed connection opened
            do! reading connection bytes |> Flow.mapError Axial.Never.absurd
        }
        |> Flow.recover (fun error -> Deferred.fail (Reasons.of' error) opened |> Flow.ignore)

    /// The connection is closed when this is done.
    let private finish life : Flow<unit, 'never, unit> = flow {
        let! _ = Deferred.succeed () life.Stop
        do! Deferred.await life.Over |> Flow.ignore |> Flow.recover (fun _ -> Flow.succeed ())
    }

    let close living : Flow<unit, 'never, unit> = finish living.Life

    /// Nothing is left of it when it is interrupted.
    let connect network host port : Flow<unit, string, Living> = flow {
        let! stop = Deferred.make ()
        let! opened = Deferred.make ()
        let! bytes = Queue.unbounded ()
        let! clock = Clock.service
        // It has a scope of its own: that of this task ends with the task, and would close the connection.
        let! over =
            living network host port bytes opened
            |> Flow.race (Deferred.await stop)
            // Work that is started like this has the real clock, unless it gets the one of the program.
            |> Flow.withClock clock
            |> Flow.startTask ()
            |> Deferred.fromTask
        let life = { Stop = stop; Over = over }
        let! connection =
            Deferred.await opened
            |> Flow.onExit (function
                | Exit.Success _ -> Flow.succeed ()
                | Exit.Failure _ -> finish life)
        return { Connection = connection; Bytes = bytes; Life = life }
    }

/// The way to one host and port. Its requests take turns.
type private Way(network: INetwork, host: string, port: int, turn: FlowSemaphore) =
    let mutable current: Living option = None

    let close () : Flow<unit, 'never, unit> =
        Flow.delay (fun () ->
            let old = current
            current <- None
            old |> Option.map Living.close |> Option.defaultValue (Flow.succeed ()))

    let connect = flow {
        do! close ()
        let! line = Living.connect network host port
        current <- Some line
        return line
    }

    let connected = flow {
        match current with
        | None -> return! connect
        | Some line ->
            let! waiting = Dequeue.size line.Bytes
            // The other side closed it, or sent something after the last answer.
            if waiting > 0 then return! connect else return line
    }

    let rec answer meaning (bytes: byte array) line = flow {
        match! Dequeue.take line.Bytes with
        | None -> return! Flow.fail "the other side closed the connection"
        | Some more ->
            let bytes = Array.append bytes more
            match meaning bytes with
            | None -> return! answer meaning bytes line
            | Some(Microsoft.FSharp.Core.Result.Ok found) -> return found
            | Some(Microsoft.FSharp.Core.Result.Error problem) -> return! Flow.fail problem
    }

    member _.Ask(patience: TimeSpan, request, meaning) =
        flow {
            let! line = connected
            do! Network.send request line.Connection |> Flow.mapError Reasons.of'
            return! answer meaning [||] line
        }
        |> Flow.timeout patience $"no answer within {patience.TotalSeconds} seconds"
        |> Flow.onExit (function
            | Exit.Success _ -> Flow.succeed ()
            // The rest of a late answer must not be taken for the next one.
            | Exit.Failure _ -> close ())
        |> Flow.localEnv ignore
        |> fun asking -> Flows.InTurn(turn, asking)

    member _.Close() = close ()

/// Connections that are kept for as long as this is.
type KeptConnections(network: INetwork) =
    let ways = ConcurrentDictionary<struct (string * int), Way>()
    interface IKept with
        member _.Ask(host, port, patience, request, meaning) = flow {
            let! turn = Semaphore.make 1
            let way = ways.GetOrAdd(struct (host, port), fun _ -> Way(network, host, port, turn))
            return! way.Ask(patience, request, meaning)
        }
    interface IDisposable with
        member _.Dispose() =
            for way in ways.Values do
                way.Close()
                |> Flow.run ()
                |> Exit.toResult
                |> Microsoft.FSharp.Core.Result.defaultWith Axial.Never.absurd

/// What the module `Connection.Keeper` does.
[<AbstractClass; Sealed>]
type Keeper =
    [<AddsServices>]
    static member Services(services: Services) = services.With<IKept>(new KeptConnections(Network.live))

    [<Elm("Connection.Keeper.ask"); Needs(typeof<IKept>)>]
    static member Ask
        (
            host: string,
            port: int64,
            limit: int64,
            request: ElmList<int64>,
            meaning: Fn<ElmList<int64>, Maybe<DotElm.Core.Result<string, 'A>>>
        ) : Task<string, 'A> =
        let request = request.ToArray()
        let wrong = if port < 1L || port > 65535L then Some $"there is no port {port}" else Bytes.wrong request
        let means bytes =
            match meaning.Call(Bytes.toElm bytes) with
            | :? Maybe<DotElm.Core.Result<string, 'A>>.Just as some ->
                match some.Item0 with
                | :? DotElm.Core.Result<string, 'A>.Ok as found -> Some(Microsoft.FSharp.Core.Result.Ok found.Item0)
                | :? DotElm.Core.Result<string, 'A>.Err as problem ->
                    Some(Microsoft.FSharp.Core.Result.Error problem.Item0)
                | _ -> None
            | _ -> None
        Task<_, _>(
            match wrong with
            | Some reason -> Flow.fail reason
            | None ->
                Flow.envWith (fun (world: World) -> world.Get<IKept>())
                |> Flow.bind (fun kept -> kept.Ask(host, int port, Limits.time limit, Array.map byte request, means))
        )
