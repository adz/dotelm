/// Bytes over TCP, for programs that speak a protocol of their own.
namespace DotElm.Connection

open System
open Axial
open Axial.Network
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/connection@1.0.0")>]
do ()

/// A connection as Elm holds it.
[<Sealed; ElmType("Connection.Raw.Connection")>]
type Line(connection: Connection) =
    inherit ElmValue()
    member _.Connection = connection
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

/// What the module `Connection.Raw` does.
[<AbstractClass; Sealed>]
type Raw =
    [<AddsServices>]
    static member Services(services: Services) = services.With<INetwork>(Network.live)

    static member private Within(limit: int64, work: Flow<World, string, 'A>) : Task<string, 'A> =
        let late = "nothing came of it in time"
        Task<_, _>(
            if limit <= 0L then
                Flow.fail late
            else
                work |> Flow.timeout (TimeSpan.FromMilliseconds(float (min limit 1_000_000_000L))) late
        )

    /// The same words as in C, where the system's own words differ.
    static member private Reason(error: NetworkError) =
        match error with
        | NetworkError.ConnectFailed _ -> "nothing accepts a connection there"
        | _ -> "the connection was lost"

    [<Elm("Connection.Raw.tcp"); Needs(typeof<INetwork>)>]
    static member Tcp(host: string, port: int64, limit: int64) : Task<string, Line> =
        if port < 1L || port > 65535L then
            Task<_, _>(Flow.fail $"there is no port {port}")
        else
            Raw.Within(
                limit,
                Flow.envWith (fun (world: World) -> world.Get<INetwork>())
                |> Flow.bind (fun network ->
                    network.Connect(Network.tcp host (int port))
                    |> Flow.localEnv ignore
                    |> Flow.mapError Raw.Reason
                    |> Flow.map Line)
            )

    [<Elm("Connection.Raw.receive")>]
    static member Receive(limit: int64, line: Line) : Task<string, ElmList<int64>> =
        Raw.Within(
            limit,
            Network.receive line.Connection
            |> Flow.mapError Raw.Reason
            |> Flow.bind (function
                | Some bytes -> Flow.succeed (ElmList<int64>.Of(Array.map int64 bytes))
                | None -> Flow.fail "the other side closed the connection")
        )

    [<Elm("Connection.Raw.send")>]
    static member Send(limit: int64, bytes: ElmList<int64>, line: Line) : Task<string, Unit> =
        let bytes = bytes.ToArray()
        match bytes |> Array.tryFind (fun value -> value < 0L || value > 255L) with
        | Some value -> Task<_, _>(Flow.fail $"a byte is 0 to 255, not {value}")
        | None ->
            Raw.Within(
                limit,
                Network.send (Array.map byte bytes) line.Connection
                |> Flow.mapError Raw.Reason
                |> Flow.map (fun () -> Unit())
            )

    [<Elm("Connection.Raw.close")>]
    static member Close<'X>(line: Line) : Task<'X, Unit> =
        Task<_, _>(Network.close line.Connection |> Flow.map (fun () -> Unit()))

    [<Elm("Connection.Raw.passed"); Needs(typeof<DotElm.Core.IClock>)>]
    static member Passed<'X>() : Task<'X, int64> =
        Flows.Now(fun world -> int64 (world.Get<DotElm.Core.IClock>().Passed))
