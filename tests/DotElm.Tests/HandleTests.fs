/// What `dotelm bind` promises for .NET objects that have to be closed.
module DotElm.Tests.HandleTests

open System
open System.Threading
open System.Threading.Tasks
open DotElm.Core
open Xunit

/// Something to close that notices what must not happen to it.
type private Resource() =
    let mutable inside = 0
    member val Closed = 0 with get, set
    member val Most = 0 with get, set
    member val UsedAfterClosing = false with get, set
    member this.Use(work: unit -> Task<int>) : Task<int> = task {
        let now = Interlocked.Increment &inside
        lock this (fun () -> this.Most <- max this.Most now)
        try
            return! work ()
        finally
            if this.Closed > 0 then this.UsedAfterClosing <- true
            Interlocked.Decrement &inside |> ignore
    }
    interface IDisposable with
        member this.Dispose() = this.Closed <- this.Closed + 1

let private pause (milliseconds: int) = task {
    do! Task.Delay milliseconds
    return 1
}
let private wait (work: Task<'a>) = work.WaitAsync(TimeSpan.FromSeconds 20.).GetAwaiter().GetResult()
let private start work = Work.Run(work, DotElm.Services.None)
let private using (handle: Handle<Resource>) (work: CancellationToken -> Task<int>) =
    start (Bound.Start(Func<_, _>(fun stop -> handle.Value.Use(fun () -> work stop)), handle))
let private failure (result: Result<Failure, 'a>) =
    match result with
    | :? Result<Failure, 'a>.Err as bad -> bad.Item0.Name
    | _ -> "none"
let private opened (resource: Resource) = Bound.Open(Func<_, _>(fun _ -> Task.FromResult resource), Sharing.OneAtATime)

[<Theory>]
[<InlineData(Sharing.OneAtATime)>]
[<InlineData(Sharing.Together)>]
let ``what was opened is closed once, when its process ends, and not used after that`` sharing =
    let resource = new Resource()
    match wait (start (Bound.Open(Func<_, _>(fun _ -> Task.FromResult resource), sharing))) with
    | :? Result<Failure, Handle<Resource>>.Ok as good ->
        Assert.Equal(1, resource.Closed)
        let mutable called = false
        let result =
            using good.Item0 (fun _ ->
                called <- true
                Task.FromResult 1)
        Assert.Equal("System.ObjectDisposedException", failure (wait result))
        Assert.False called
        Assert.Equal("none", failure (wait (start (Bound.Close good.Item0))))
        Assert.Equal(1, resource.Closed)
    | _ -> failwith "it did not open"

[<Fact>]
let ``calls take turns, unless the object is shared`` () =
    let most sharing =
        let resource = new Resource()
        let handle = Bound.Borrow(resource, sharing)
        let calls = [| for _ in 1..8 -> using handle (fun _ -> pause 20) |]
        wait (Task.WhenAll calls) |> ignore
        resource.Most
    Assert.Equal(1, most Sharing.OneAtATime)
    Assert.InRange(most Sharing.Together, 2, 8)

[<Fact>]
let ``closing asks a call to stop, waits for it, and lets no other in`` () =
    let resource = new Resource()
    let handle = Bound.Borrow(resource, Sharing.OneAtATime)
    let began = TaskCompletionSource()
    let slow =
        using handle (fun stop -> task {
            began.SetResult()
            try
                do! Task.Delay(Timeout.Infinite, stop)
            with :? OperationCanceledException ->
                do! Task.Delay 100
            stop.ThrowIfCancellationRequested()
            return 1
        })
    began.Task.Wait()
    let queued = using handle (fun _ -> Task.FromResult 1)
    Assert.Equal("none", failure (wait (start (Bound.Close handle))))
    Assert.Equal("System.ObjectDisposedException", failure (wait slow))
    Assert.Equal("System.ObjectDisposedException", failure (wait queued))
    Assert.Equal((1, false), (resource.Closed, resource.UsedAfterClosing))

[<Fact>]
let ``two calls that use the same two handles in either order both end`` () =
    let one = Bound.Borrow(new Resource(), Sharing.OneAtATime)
    let two = Bound.Borrow(new Resource(), Sharing.OneAtATime)
    let both (first: Handle) (second: Handle) = start (Bound.Start(Func<_, _>(fun _ -> pause 1), first, second))
    let calls = [| for index in 1..40 -> if index % 2 = 0 then both one two else both two one |]
    Assert.All(wait (Task.WhenAll calls), fun result -> Assert.Equal("none", failure result))
    Assert.Equal("none", failure (wait (both one one)))

[<Fact>]
let ``an object given again keeps its handle, and closes with the last that opened it`` () =
    let resource = new Resource()
    let andThen (next: 'a -> DotElm.Core.Task<Failure, 'b>) work =
        Tasks.AndThen(
            { new DotElm.Fn<'a, DotElm.Core.Task<Failure, 'b>>() with
                member _.Call value = next value
            },
            work
        )
    let again =
        opened resource
        |> andThen (fun outer ->
            Task<_, _>(Axial.Flow.scoped (opened resource).Flow)
            |> andThen (fun inner ->
                Assert.Same(outer, inner)
                Assert.Equal(0, resource.Closed)
                Bound.Start(Func<_, _>(fun _ -> Task.FromResult 1), outer)))
    Assert.Equal("none", failure (wait (start again)))
    Assert.Equal(1, resource.Closed)
