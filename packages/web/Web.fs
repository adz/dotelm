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

    /// The answer of a server that stops, unless there is one already.
    static member private TurnAway(asked: Asked) : Flow<'env, 'error, unit> =
        Deferred.succeed (Raw.Empty 503) asked.Reply |> Flow.ignore

    /// Whoever waits always gets an answer: also after a fault, and when the program is stopped halfway.
    static member private Answer
        (listen: IListen, asked: Asked, work: Flow<World, DotElm.Core.Never, Parts>)
        : Flow<World, DotElm.Core.Never, Unit> =
        work
        |> Flow.exit
        |> Flow.bind (function
            | Exit.Success parts -> Deferred.succeed (Raw.Response parts) asked.Reply |> Flow.ignore
            | Exit.Failure cause when (Cause.defects cause).IsEmpty -> Raw.TurnAway asked
            | Exit.Failure cause -> flow {
                for fault in Cause.defects cause do
                    do!
                        listen.Fault $"{asked.Request.Method} {asked.Request.Target}: {fault.Message}"
                        |> Flow.provide ()
                do! Deferred.succeed (Raw.Empty 500) asked.Reply |> Flow.ignore
              })
        |> Flow.ensuring (Raw.TurnAway asked)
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
            let! isOver = Deferred.make ()
            let ask request = flow {
                let! reply = Deferred.make ()
                let asked = { Request = request; Reply = reply }
                do! Queue.offer asked waiting |> Flow.ignore
                // Whoever comes when nobody takes requests any more. Looked at after the offer, so that a request is
                // either seen here or found in the queue.
                let! over = Deferred.poll isOver
                if over.IsSome then do! Raw.TurnAway asked
                return! Deferred.await reply
            }
            let turnAway () = flow {
                do! Deferred.succeed () isOver |> Flow.ignore
                let! left = Dequeue.takeAll waiting
                for asked in left do
                    do! Raw.TurnAway asked
            }
            if port < 1L || port > 65535L then return! Flow.fail $"there is no port {port}"
            do! listen.At(address, int port, ask) |> Flow.localEnv ignore
            // The end goes the other way round: nobody new, then the answers under way, and the connections last, so
            // that everyone who asked still gets an answer.
            let! start = Flows.Group 4_000.
            do! Flow.scopeResource (Resource.create (Flow.succeed ()) turnAway)
            while true do
                let next = Dequeue.take waiting
                let! asked = if listen.IsSimulated then Flows.Waiting next else next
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
                do! Flow.sync (fun () -> start (Task<_, _>(Raw.Answer(listen, asked, parts))))
            return Unit()
        }
        Task<_, _>(Flow.scoped work)

    [<Elm("Web.Raw.toString")>]
    static member ToString(page: MarkupNode<DotElm.Core.Never>) : string = Markup.Write page
