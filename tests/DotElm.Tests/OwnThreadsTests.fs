module DotElm.Tests.OwnThreadsTests

open System
open System.Threading
open DotElm.Compiler
open Xunit

[<Fact>]
let ``results keep the order of the items, however many threads there are`` () =
    for atOnce in [ 0; 1; 3; 64 ] do
        for count in [ 0; 1; 2; 100 ] do
            let items = Array.init count id
            Assert.Equal<int array>(Array.map ((*) 2) items, OwnThreads.map atOnce ((*) 2) items)

[<Fact>]
let ``no more than the limit run at once, and none on a shared thread`` () =
    let mutable running, most, shared = 0, 0, 0
    let gate = obj ()
    let work _ =
        lock gate (fun () ->
            running <- running + 1
            most <- max most running
            if Thread.CurrentThread.IsThreadPoolThread then shared <- shared + 1)
        Thread.Sleep 5
        lock gate (fun () -> running <- running - 1)
    // A thread of its own asks, because the one that asks takes part.
    let asking = Thread(fun () -> OwnThreads.map 3 work (Array.init 30 id) |> ignore)
    asking.Start()
    asking.Join()
    Assert.Equal((3, 0), (most, shared))

[<Fact>]
let ``the first failure stops the rest and is thrown again as it was`` () =
    let mutable started = 0
    let work item =
        Interlocked.Increment &started |> ignore
        if item = 2 then invalidOp "third" else Thread.Sleep 2
    let error = Assert.Throws<InvalidOperationException>(fun () -> OwnThreads.map 2 work (Array.init 1000 id) |> ignore)
    Assert.Equal("third", error.Message)
    Assert.InRange(started, 3, 20)
