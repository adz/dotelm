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
    Assert.Equal("1111111111122121111111112111111111112111", found)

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

/// What one process of the scenario does, one after the other.
type private Doing =
    | Opening
    | Sleeping of float
    | Failing

/// Six processes open things, wait and fail, and one more stops some of them at moments that the seed decides.
let private storm (seed: int64) =
    let chance = Random(int seed)
    let story = List<string>()
    let say line = story.Add line
    let opening name : Work<Unit> =
        Work.Open(
            (fun _ _ -> task {
                do! System.Threading.Tasks.Task.Yield()
                say $"open {name}"
                return Result<string, string>.Ok name :> Result<string, string>
            }),
            fun (name: string) -> task {
                do! System.Threading.Tasks.Task.Yield()
                say $"close {name}"
            }
        )
        |> andThen (fun _ -> now Unit)
    let doing (owner: int) place what : Work<Unit> =
        match what with
        | Opening -> opening $"{owner} {place}"
        | Sleeping time -> sleep time
        | Failing -> Tasks.Fail "on purpose"
    let plan _ = [
        for _ in 1 .. chance.Next(1, 7) ->
            match chance.Next 8 with
            | 0 -> Failing
            | 1
            | 2
            | 3 -> Sleeping(float (chance.Next 4))
            | _ -> Opening
    ]
    let processes = List<Process>()
    let start owner =
        plan ()
        |> List.indexed
        |> List.fold (fun work (place, what) -> work |> andThen (fun _ -> doing owner place what)) (now Unit)
        |> spawn
        |> andThen (fun started ->
            now (fun () ->
                processes.Add started
                Unit()))
    let stop _ =
        let victim = chance.Next 6
        sleep (float (chance.Next 4))
        |> andThen (fun _ -> Tasks.Kill processes[victim]: Work<Unit>)
        |> andThen (fun _ ->
            now (fun () ->
                say $"stopped {victim}"
                Unit()))
    let all = [ for owner in 0..5 -> start owner ] @ [ for _ in 1..3 -> stop () ] @ [ sleep 100. ]
    run (ordered seed) (all |> List.reduce (fun first next -> first |> andThen (fun _ -> next))) |> ignore
    List.ofSeq story

/// What is open after each line, for each process, the last first.
let private isRight (story: string list) =
    let step (state: Map<string, string list>) (line: string) =
        let words = line.Split ' '
        let isOpen = state |> Map.tryFind words[1] |> Option.defaultValue []
        match words[0], isOpen with
        | "open", _ -> state |> Map.add words[1] (words[2] :: isOpen)
        | "close", last :: others when last = words[2] -> state |> Map.add words[1] others
        | "stopped", [] -> state
        | _ -> failwith $"'{line}' is wrong while {isOpen} is open"
    let left = story |> List.fold step Map.empty |> Map.toList |> List.collect snd
    if not left.IsEmpty then failwith $"still open: {left}"

[<Fact>]
let ``in 500 storms everything opened is closed once, the last first, and before a stop is done`` () =
    let stories = [ for seed in 1L .. 500L -> seed, storm seed ]
    for seed, story in stories do
        try
            isRight story
        with problem ->
            let story = String.concat "\n" story
            failwith $"seed {seed}: {problem.Message}\n{story}"
    // The scenario must do something, also with a stop in the middle of work.
    Assert.True(stories |> List.sumBy (snd >> List.filter _.StartsWith("open") >> List.length) > 3000)
    Assert.Equal<string list>(storm 7L, storm 7L)
