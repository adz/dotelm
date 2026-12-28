/// Many processes that open, wait, fail and are stopped, in the orders of many seeds.
module DotElm.Tests.StormTests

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

let private ordered (seed: int64) = Services.None.With<IClock>(SimulatedClock()).With<Seed>(Seed seed)

/// Opening and closing each take a turn, as they do for a connection.
let private opening (say: string -> unit) name : Work<Unit> =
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
    let doing (owner: int) place what : Work<Unit> =
        match what with
        | Opening -> opening say $"{owner} {place}"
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

/// A part of something larger: it opens, waits, may fail, and says when it came to its end.
let private part (chance: Random) (story: List<string>) owner =
    let isFailing = chance.Next 4 = 0
    let steps = [
        for place in 1 .. chance.Next(1, 5) do
            sleep (float (chance.Next 5))
            opening story.Add $"{owner} {place}"
        sleep (float (chance.Next 5))
        if isFailing then now (fun () -> story.Add $"failed {owner}") |> andThen (fun _ -> Tasks.Fail $"{owner}")
        now (fun () ->
            story.Add $"finished {owner}"
            Unit())
    ]
    steps |> List.reduce (fun first next -> first |> andThen (fun _ -> next))

let private outcome (services: Services) (work: Work<'a>) =
    match (Work.Run(work, services)).GetAwaiter().GetResult() with
    | :? Result<string, 'a>.Ok as good -> Choice1Of2 good.Item0
    | :? Result<string, 'a>.Err as bad -> Choice2Of2 bad.Item0
    | _ -> failwith "no result"

let private has (line: string) (story: string list) = List.exists (fun (one: string) -> one.StartsWith line) story

/// Runs a scenario for many seeds, and says which seed broke the promise.
let private always (scenario: int64 -> List<string> -> unit) =
    for seed in 1L .. 500L do
        let story = List<string>()
        try
            scenario seed story
            isRight [
                for line in story do
                    if line.StartsWith "open" || line.StartsWith "close" then line
            ]
        with problem ->
            let story = String.concat "\n" story
            failwith $"seed {seed}: {problem.Message}\n{story}"

/// The outcome is written into the story too, so that anything closed later shows.
[<Fact>]
let ``work done together has closed everything before its outcome is known, and fails when a part does`` () =
    let mutable failures = 0
    always (fun seed story ->
        let chance = Random(int seed)
        let parts = [ for owner in 1..4 -> part chance story owner ]
        let work = Flows.Together parts
        let known =
            Tasks.AndThen(
                { new Fn<Unit, Work<Unit>>() with
                    member _.Call _ =
                        now (fun () ->
                            story.Add "known"
                            Unit())
                },
                work
            )
        let known =
            Tasks.OnError(
                { new Fn<string, Work<Unit>>() with
                    member _.Call problem =
                        now (fun () ->
                            story.Add "known"
                            Unit())
                        |> andThen (fun _ -> Tasks.Fail problem)
                },
                known
            )
        let result = outcome (ordered seed) known
        let lines = List.ofSeq story
        Assert.Equal("known", List.last lines)
        match result with
        | Choice1Of2 _ ->
            Assert.False(has "failed" lines)
            Assert.Equal(4, lines |> List.filter _.StartsWith("finished") |> List.length)
        | Choice2Of2 owner ->
            failures <- failures + 1
            // The first failure is the one that is told.
            Assert.Equal($"failed {owner}", lines |> List.find _.StartsWith("failed")))
    Assert.InRange(failures, 100, 450)

[<Fact>]
let ``work with a time limit is finished or stopped, and has closed everything either way`` () =
    let mutable late = 0
    always (fun seed story ->
        let chance = Random(int seed)
        let limit = float (chance.Next 12)
        let work = Task<_, _>(Flows.Within(limit, 1000., part chance story 1))
        let known =
            work
            |> andThen (fun result ->
                now (fun () ->
                    story.Add "known"
                    result))
        let lines () = List.ofSeq story
        match outcome (ordered seed) known with
        | Choice1Of2(ValueSome _) -> Assert.True(has "finished" (lines ()))
        | Choice1Of2 ValueNone ->
            late <- late + 1
            // It may just have come to its end when the time was over, but it has not failed.
            Assert.Equal("known", List.last (lines ()))
        | Choice2Of2 _ -> Assert.True(has "failed" (lines ())))
    Assert.InRange(late, 50, 450)
