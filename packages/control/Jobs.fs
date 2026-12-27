namespace DotElm.Control

open System.Threading
open Axial
open DotElm
open DotElm.Core

/// A value that several loops and jobs can see.
[<Sealed; ElmType("Jobs.Work.Shared")>]
type Shared<'A>(first: 'A) =
    inherit ElmValue()
    let mutable current = box first
    member _.Value
        with get () = unbox<'A> (Volatile.Read &current)
        and set (value: 'A) = Volatile.Write(&current, box value)
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

/// Values on their way from one part of a program to another. It holds so many at most. Putting one in never waits:
/// when it is full the oldest is lost, and counted.
[<Sealed; ElmType("Jobs.Work.Queue")>]
type Queue<'A> internal (size: int, values: Axial.Queue<'A>) =
    inherit ElmValue()
    let mutable told = 0L
    member internal _.Put value = values |> Axial.Queue.offer value |> Flow.map (fun _ -> Unit())
    /// All there is, and how many were lost since the last time. It waits until there is something.
    member internal _.Take() = flow {
        let! taken = values |> Dequeue.takeBetween 1 size |> Flows.Waiting
        let! stats = Dequeue.stats values
        let lost = stats.Evicted - Interlocked.Exchange(&told, stats.Evicted)
        return ElmTuple<_, _>(ElmList<'A>.Of(Array.ofList taken), lost)
    }
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

[<AbstractClass; Sealed>]
type Jobs =
    [<Elm("Jobs.Work.shared")>]
    static member Shared<'A, 'X>(first: 'A) : Task<'X, Shared<'A>> = Flows.Now(fun _ -> Shared first)

    [<Elm("Jobs.Work.get")>]
    static member Get<'A, 'X>(shared: Shared<'A>) : Task<'X, 'A> = Flows.Now(fun _ -> shared.Value)

    [<Elm("Jobs.Work.set")>]
    static member Set<'A, 'X>(shared: Shared<'A>, value: 'A) : Task<'X, Unit> =
        Flows.Now(fun _ ->
            shared.Value <- value
            Unit())

    [<Elm("Jobs.Work.together")>]
    static member Together(works: ElmList<Task<'X, Unit>>) : Task<'X, Unit> =
        Flows.Together(List.ofSeq (works.ToArray()))

    [<Elm("Jobs.Work.timeout"); Needs(typeof<DotElm.Core.IClock>)>]
    static member Timeout<'A, 'X>(milliseconds: int64, error: 'X, work: Task<'X, 'A>) : Task<'X, 'A> =
        let inTime =
            function
            | ValueSome value -> Flow.succeed value
            | ValueNone -> Flow.fail error
        Task<_, _>(Flows.Within(float milliseconds, 1000., work) |> Flow.bind inTime)

    [<Elm("Jobs.Work.queue")>]
    static member Queue<'A, 'X>(size: int64) : Task<'X, Queue<'A>> =
        let size = int (System.Math.Clamp(size, 1L, 1_000_000L))
        Task<_, _>(Axial.Queue.sliding size |> Flow.map (fun values -> Queue(size, values)))

    [<Elm("Jobs.Work.put")>]
    static member Put<'A, 'X>(queue: Queue<'A>, value: 'A) : Task<'X, Unit> = Task<_, _>(queue.Put value)

    [<Elm("Jobs.Work.take")>]
    static member Take<'A, 'X>(queue: Queue<'A>) : Task<'X, ElmTuple<ElmList<'A>, int64>> = Task<_, _>(queue.Take())
