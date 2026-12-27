/// What the module `Web.Raw` does.
namespace DotElm.Web

open Axial
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/web@1.0.0")>]
do ()

type private Pair = ElmTuple<string, string>
type private Parts = ElmTuple<int64, ElmList<Pair>, string>

/// A request, and where its answer is waited for.
type private Asked = { Request: Request; Reply: Deferred<Axial.Never, Response> }

[<AbstractClass; Sealed>]
type Raw =
    [<AddsServices>]
    static member Services(services: Services) = services.With<IListen>(Kestrel())

    static member private Empty status = { Status = status; Headers = []; Body = "" }

    static member private Response(parts: Parts) = {
        Status = int parts.Item0
        Headers = [ for header in parts.Item1.ToArray() -> header.Item0, header.Item1 ]
        Body = parts.Item2
    }

    /// Whoever waits always gets an answer: also after a fault, and when the program is stopped halfway.
    static member private Answer
        (listen: IListen, asked: Asked, work: Flow<World, DotElm.Core.Never, Parts>)
        : Flow<World, DotElm.Core.Never, Unit> =
        work
        |> Flow.exit
        |> Flow.bind (function
            | Exit.Success parts -> Deferred.succeed (Raw.Response parts) asked.Reply |> Flow.ignore
            | Exit.Failure cause -> flow {
                for fault in Cause.defects cause do
                    do!
                        listen.Fault $"{asked.Request.Method} {asked.Request.Target}: {fault.Message}"
                        |> Flow.provide ()
                do! Deferred.succeed (Raw.Empty 500) asked.Reply |> Flow.ignore
              })
        |> Flow.ensuring (Deferred.succeed (Raw.Empty 503) asked.Reply |> Flow.ignore)
        |> Flow.map Unit

    [<Elm("Web.Raw.serve"); Needs(typeof<IListen>)>]
    static member Serve
        (
            address: string,
            port: int64,
            answer: Fn<string, Fn<string, Fn<ElmList<Pair>, Fn<string, Task<DotElm.Core.Never, Parts>>>>>
        ) : Task<string, Unit> =
        let work: Flow<World, string, Unit> = flow {
            let! listen = Flow.envWith (fun (world: World) -> world.Get<IListen>())
            let! waiting = Queue.unbounded ()
            let ask request = flow {
                let! reply = Deferred.make ()
                do! Queue.offer { Request = request; Reply = reply } waiting |> Flow.ignore
                return! Deferred.await reply
            }
            if port < 1L || port > 65535L then return! Flow.fail $"there is no port {port}"
            do! listen.At(address, int port, ask) |> Flow.localEnv ignore
            while true do
                let! asked = Dequeue.take waiting
                let headers = asked.Request.Headers |> List.map Pair |> Array.ofList
                // Each answer is a process of its own, so that a slow one holds nobody up. The function itself only
                // makes a task, but a fault in it is one of that request too.
                let parts =
                    Flow.delay (fun () ->
                        Apply
                            .Call4(
                                answer,
                                asked.Request.Method,
                                asked.Request.Target,
                                ElmList<Pair>.Of headers,
                                asked.Request.Body
                            )
                            .Flow)
                do! Flows.Spawn(Task<_, _>(Raw.Answer(listen, asked, parts))).Flow |> Flow.ignore
            return Unit()
        }
        Task<_, _>(Flow.scoped work)

    [<Elm("Web.Raw.toString")>]
    static member ToString(page: MarkupNode<DotElm.Core.Never>) : string = Markup.Write page
