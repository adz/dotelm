namespace DotElm.Control

open System.Threading
open System.Threading.Tasks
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
type Queue<'A>(size: int) =
    inherit ElmValue()
    let waiting = System.Collections.Generic.Queue<'A>()
    let gate = obj ()
    let mutable lost = 0L
    let mutable arrival = TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)
    member _.Put(value: 'A) =
        lock gate (fun () ->
            if waiting.Count = size then
                waiting.Dequeue() |> ignore
                lost <- lost + 1L
            waiting.Enqueue value
            arrival.TrySetResult() |> ignore)
    /// All there is, and how many were lost since the last time. It waits until there is something.
    member _.Take(stop: CancellationToken) : Task<struct ('A array * int64)> = task {
        let mutable taken = ValueNone
        while taken.IsNone do
            do! arrival.Task.WaitAsync stop
            lock gate (fun () ->
                if waiting.Count > 0 then
                    taken <- ValueSome struct (waiting.ToArray(), lost)
                    waiting.Clear()
                    lost <- 0L
                if arrival.Task.IsCompleted then
                    arrival <- TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously))
        return taken.Value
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

    [<Elm("Jobs.Work.queue")>]
    static member Queue<'A, 'X>(size: int64) : Task<'X, Queue<'A>> =
        Flows.Now(fun _ -> Queue(int (System.Math.Clamp(size, 1L, 1_000_000L))))

    [<Elm("Jobs.Work.put")>]
    static member Put<'A, 'X>(queue: Queue<'A>, value: 'A) : Task<'X, Unit> =
        Flows.Now(fun _ ->
            queue.Put value
            Unit())

    [<Elm("Jobs.Work.take")>]
    static member Take<'A, 'X>(queue: Queue<'A>) : Task<'X, ElmTuple<ElmList<'A>, int64>> =
        let work =
            Flows.Await(fun stop -> task {
                let! struct (values, lost) = queue.Take stop
                return ElmTuple<_, _>(ElmList<'A>.Of values, lost)
            })
        work
