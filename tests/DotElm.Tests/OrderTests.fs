/// A seed decides which of the things that are ready goes first, so that a mistake in the order is found and can be
/// seen again.
module DotElm.Tests.OrderTests

open System
open System.Collections.Generic
open DotElm
open DotElm.Core
open Xunit

type private Work = DotElm.Core.Work
type private Work<'a> = DotElm.Core.Task<string, 'a>

let private andThen (next: 'a -> Work<'b>) (first: Work<'a>) : Work<'b> =
    Tasks.AndThen(
        { new Fn<'a, Work<'b>>() with
            member _.Call value = next value
        },
        first
    )
let private now (work: unit -> 'a) : Work<'a> = Work.Now(fun _ -> work ())
let private sleep milliseconds : Work<Unit> = Tasks.Sleep milliseconds
let private spawn (work: Work<'a>) : Work<Process> = Tasks.Spawn work

let private run (services: Services) (work: Work<'a>) =
    match (Work.Run(work, services)).GetAwaiter().GetResult() with
    | :? Result<string, 'a>.Ok as good -> good.Item0
    | _ -> failwith "no result"

let private simulated () = Services.None.With<IClock>(SimulatedClock())
let private ordered (seed: int64) = (simulated ()).With<Seed>(Seed seed)

/// Two processes each add one to a number, which they read and write in two steps.
let private counted services =
    let story = List<string>()
    let mutable number = 0
    let add name =
        now (fun () ->
            story.Add(name + " reads")
            number)
        |> andThen (fun before ->
            now (fun () ->
                story.Add(name + " writes")
                number <- before + 1
                Unit()))
    let work =
        spawn (add "a")
        |> andThen (fun _ -> spawn (add "b"))
        |> andThen (fun _ -> sleep 10.)
        |> andThen (fun _ -> now (fun () -> number))
    run services work, List.ofSeq story

[<Fact>]
let ``some seeds find a change that gets lost, and others do not`` () =
    let found = [ for seed in 1L .. 50L -> fst (counted (ordered seed)) ] |> List.distinct |> List.sort
    Assert.Equal<int list>([ 1; 2 ], found)

[<Fact>]
let ``the same seed gives the same story`` () =
    let stories () = [ for seed in 1L .. 50L -> counted (ordered seed) ]
    let first = stories ()
    Assert.Equal<(int * string list) list>(first, stories ())
    Assert.True((List.distinct first).Length > 4, "All seeds tell nearly the same.")

/// Written down, as a seed from one computer has to show the mistake on another.
[<Fact>]
let ``a seed means the same in every run of the tests`` () =
    let found = String.Concat [ for seed in 1L .. 40L -> string (fst (counted (ordered seed))) ]
    Assert.Equal("1111111111111121111111112111111111111111", found)

[<Fact>]
let ``with a seed, waiting for something real is a fault`` () =
    let real: Work<int> =
        Work.Start(fun _ _ -> task {
            do! System.Threading.Tasks.Task.Delay 20
            return Result<string, int>.Ok 1 :> Result<string, int>
        })
    Assert.Equal(1, run (simulated ()) real)
    let problem = Assert.Throws<InvalidOperationException>(fun () -> run (ordered 1L) real |> ignore)
    Assert.Contains("nothing may wait for the real world", problem.Message)

[<Fact>]
let ``without a seed the order is the one of Elm`` () =
    Assert.Equal((2, [ "a reads"; "a writes"; "b reads"; "b writes" ]), counted (simulated ()))

[<Fact>]
let ``what wakes at one moment wakes in any order, and what wakes earlier goes first`` () =
    let woken seed =
        let story = List<string>()
        let say line milliseconds =
            sleep milliseconds
            |> andThen (fun _ ->
                now (fun () ->
                    story.Add line
                    Unit()))
        let work =
            spawn (say "late" 20.)
            |> andThen (fun _ -> spawn (say "a" 5.))
            |> andThen (fun _ -> spawn (say "b" 5.))
            |> andThen (fun _ -> sleep 50.)
        run (ordered seed) work |> ignore
        List.ofSeq story
    let found = [ for seed in 1L .. 50L -> woken seed ] |> List.distinct |> List.sort
    Assert.Equal<string list list>([ [ "a"; "b"; "late" ]; [ "b"; "a"; "late" ] ], found)

/// Work that is over at once goes on without a wait in .NET, and other work comes back later. A seed must not notice.
[<Fact>]
let ``work of a simulated service gives the same story whether it is over at once or later`` () =
    let told (seed: int64) (wait: unit -> Threading.Tasks.Task) =
        let story = List<string>()
        let step name : Work<Unit> =
            let work =
                Axial.Flow.fromTask (fun _ -> task {
                    do! wait ()
                    lock story (fun () -> story.Add name)
                    return Unit()
                })
            Task<_, _>(Flows.Simulated work)
        let three name =
            step (name + "1") |> andThen (fun _ -> step (name + "2")) |> andThen (fun _ -> step (name + "3"))
        let work =
            [ "a"; "b"; "c" ]
            |> List.map (fun name -> spawn (three name) |> andThen (fun _ -> now Unit))
            |> List.reduce (fun first next -> first |> andThen (fun _ -> next))
            |> andThen (fun _ -> sleep 10.)
        run (ordered seed) work |> ignore
        List.ofSeq story
    for seed in 1L .. 30L do
        let atOnce = told seed (fun () -> Threading.Tasks.Task.CompletedTask)
        Assert.Equal<string list>(atOnce, told seed (fun () -> Threading.Tasks.Task.Delay 1))

/// Each process does some work on other threads, which takes a different time in each run, and tells of it.
[<Fact>]
let ``work of a simulated service is one step, however long it takes`` () =
    let told (seed: int64) =
        let story = List<string>()
        let slow name : Work<Unit> =
            let work =
                Axial.Flow.attemptBlocking (fun _ ->
                    Threading.Thread.Sleep(Random.Shared.Next 3)
                    lock story (fun () -> story.Add name)
                    Unit())
                |> Axial.Flow.mapError _.Message
            Task<_, _>(Flows.Simulated work)
        let three name =
            slow (name + "1") |> andThen (fun _ -> slow (name + "2")) |> andThen (fun _ -> slow (name + "3"))
        let work =
            [ "a"; "b"; "c" ]
            |> List.map (fun name -> spawn (three name) |> andThen (fun _ -> now Unit))
            |> List.reduce (fun first next -> first |> andThen (fun _ -> next))
            |> andThen (fun _ -> sleep 10.)
        run (ordered seed) work |> ignore
        List.ofSeq story
    let stories () = [ for seed in 1L .. 30L -> told seed ]
    let first = stories ()
    Assert.All(first, fun story -> Assert.Equal(9, story.Length))
    Assert.Equal<string list list>(first, stories ())
    Assert.True((List.distinct first).Length > 10, "All seeds tell nearly the same.")
