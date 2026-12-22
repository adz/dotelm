/// A program's logic runs alone, one message at a time, and everything else beside it and beside each other.
module DotElm.Tests.RunTests

open System
open System.Collections.Generic
open System.Threading
open Axial
open DotElm
open DotElm.Core
open Xunit

type private Work<'a> = DotElm.Core.Task<string, 'a>

let private real = Services.None.With<DotElm.Core.IClock>(SystemClock())
let private elm (work: Flow<World, string, 'a>) : Work<'a> = Task<_, _> work
let private spawn (work: Work<'a>) : Flow<World, string, Process> = (Tasks.Spawn work: Work<Process>).Flow
let private now work : Flow<World, string, 'a> = Flow.sync work
let private runs services (work: Work<'a>) =
    match
        (work.Start(services, CancellationToken.None)).WaitAsync(TimeSpan.FromSeconds 30.).GetAwaiter().GetResult()
    with
    | Ok value -> value
    | Error problem -> failwith problem

[<Fact>]
let ``Elm code of several processes runs at the same time`` () =
    use meeting = new Barrier 3
    // Each waits for the others while it calculates, so one after another would never get there.
    let calculation = flow {
        do! Flow.sleep (TimeSpan.FromMilliseconds 1.)
        return! now (fun () -> meeting.SignalAndWait(TimeSpan.FromSeconds 10.))
    }
    let main = flow {
        let! _ = spawn (elm calculation)
        let! _ = spawn (elm calculation)
        return! calculation
    }
    Assert.True(runs real (elm main), "they ran one after another")

[<Fact>]
let ``the logic runs alone and gets every message, however many processes send`` () =
    let run = Run(real, CancellationToken.None)
    let mutable inside, most, model = 0, 0, 0
    let update () =
        most <- max most (Interlocked.Increment &inside)
        // Lost unless nothing else changes the model meanwhile.
        let before = model
        Thread.SpinWait 50
        model <- before + 1
        Interlocked.Decrement &inside |> ignore
    let sender = flow {
        for _ in 1..50 do
            do! Flow.sleep TimeSpan.Zero
            do! now (fun () -> run.Post update)
    }
    run.Post(fun () ->
        for _ in 1..200 do
            run.Start(elm sender, ignore))
    run.Completion().WaitAsync(TimeSpan.FromSeconds 30.).GetAwaiter().GetResult()
    Assert.Equal((10000, 1), (model, most))

[<Fact>]
let ``with a simulated clock a run repeats exactly`` () =
    let arrivals () =
        let random = Random 7
        let found = List<struct (int * int)>()
        let one id sleeps = flow {
            for step, sleep in List.indexed sleeps do
                do! Flow.sleep (TimeSpan.FromMilliseconds(float (sleep: int)))
                do! now (fun () -> found.Add(struct (id, step)))
        }
        let main = flow {
            for id in 1..500 do
                let! _ = spawn (elm (one id [ for _ in 1..3 -> random.Next 40 ]))
                ()
            do! Flow.sleep (TimeSpan.FromSeconds 10.)
        }
        runs (Services.None.With<DotElm.Core.IClock>(SimulatedClock())) (elm main)
        List.ofSeq found
    let first = arrivals ()
    Assert.Equal(1500, first.Length)
    for _ in 1..5 do
        Assert.Equal<struct (int * int) list>(first, arrivals ())

[<Fact>]
let ``a run stops while its processes calculate and wait, and closes what they have open`` () =
    for round in 1..200 do
        let mutable opened, closed = 0, 0
        let resource =
            Resource.create (now (fun () -> Interlocked.Increment &opened |> ignore)) (fun () ->
                Flow.sync (fun () -> Interlocked.Increment &closed |> ignore))
        let one = flow {
            do! Flow.scopeResource resource
            for _ in 1..1000 do
                do! Flow.sleep TimeSpan.Zero
        }
        let main = flow {
            for _ in 1..8 do
                let! _ = spawn (elm one)
                ()
            do! Flow.sleep (TimeSpan.FromHours 1.)
        }
        use stop = new CancellationTokenSource()
        let running = (elm main).Start(real, stop.Token)
        Thread.SpinWait(round * 200)
        stop.Cancel()
        Assert.ThrowsAny<OperationCanceledException>(fun () ->
            running.WaitAsync(TimeSpan.FromSeconds 20.).GetAwaiter().GetResult() |> ignore)
        |> ignore
        Assert.Equal(opened, closed)

[<Fact>]
let ``a stopped process goes no further, even in an endless loop that waits for nothing`` () =
    let rec forever () : Work<Unit> =
        Tasks.AndThen(
            { new Fn<int, Work<Unit>>() with
                member _.Call _ = forever ()
            },
            Tasks.Succeed 1
        )
    let main = flow {
        do! Flow.sleep TimeSpan.Zero
        let! endless =
            spawn (
                Tasks.AndThen(
                    { new Fn<Unit, Work<Unit>>() with
                        member _.Call _ = forever ()
                    },
                    Tasks.Sleep 1.
                )
            )
        do! Flow.sleep (TimeSpan.FromMilliseconds 20.)
        let! _ = (Tasks.Kill endless: Work<Unit>).Flow
        return "stopped"
    }
    Assert.Equal("stopped", runs real (elm main))

/// Measures the memory of the whole test process, so nothing else may run.
[<Collection "alone">]
type MemoryTests() =
    [<Fact>]
    member _.``work that repeats for a long time keeps no memory of it``() =
        let mutable ticks = 0
        let tick =
            elm (
                now (fun () ->
                    ticks <- ticks + 1
                    Unit())
            )
        let main millions = flow {
            let! timer = spawn (Flows.Every(1., tick): Work<Unit>)
            do! Flow.sleep (TimeSpan.FromMilliseconds(float millions))
            let! _ = (Tasks.Kill timer: Work<Unit>).Flow
            return GC.GetTotalMemory true
        }
        let simulated = Services.None.With<DotElm.Core.IClock>(SimulatedClock())
        let few = runs simulated (elm (main 1000))
        let many = runs (Services.None.With<DotElm.Core.IClock>(SimulatedClock())) (elm (main 100000))
        Assert.InRange(ticks, 100000, 101001)
        Assert.True(many - few < 2_000_000L, $"{many - few} bytes more")
