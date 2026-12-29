/// Jobs inside time limits inside jobs, in the orders of many seeds, compared with a model that only calculates.
module Example.Control.Tests.JobsStormTests

open System
open System.Collections.Generic
open DotElm
open DotElm.Core
open DotElm.Control
open Xunit

type private Work<'a> = DotElm.Core.Task<string, 'a>

type private Plan =
    | Sleeping of int
    | Failing of string
    | Opening of string
    | Steps of Plan list
    | Together of string * Plan list
    | InTime of string * int * Plan
    /// Goes on after a failure of the plan in it.
    | Calm of Plan

/// The numbers are so large that two things hardly ever happen at the same moment.
let rec private planned (chance: Random) depth place : Plan =
    let inner count = [ for number in 1..count -> planned chance (depth - 1) $"{place}.{number}" ]
    let time () = chance.Next(1, 1_000_000)
    match if depth = 0 then chance.Next 5 else chance.Next 12 with
    | 0
    | 1 -> Sleeping(time ())
    | 2 -> Steps [ Sleeping(time ()); Failing place ]
    | 3
    | 4 -> Steps [ Opening place; Sleeping(time ()) ]
    | 5
    | 6 -> Steps(inner (chance.Next(2, 4)))
    | 7
    | 8
    | 9 -> Together(place, inner (chance.Next(2, 5)))
    | 10 -> InTime(place, time (), planned chance (depth - 1) $"{place}.1")
    | _ -> Calm(planned chance (depth - 1) $"{place}.1")

/// When it is over, and with which failure.
let rec private expected start plan : int * string option =
    match plan with
    | Sleeping time -> start + time, None
    | Failing name -> start, Some $"{name} failed"
    | Opening _ -> start, None
    | Steps plans ->
        let step (time, failure) plan = if Option.isSome failure then time, failure else expected time plan
        plans |> List.fold step (start, None)
    | Together(_, plans) ->
        let ends = plans |> List.map (expected start)
        match ends |> List.filter (snd >> Option.isSome) with
        | [] -> ends |> List.maxBy fst
        | failed -> failed |> List.minBy fst
    | InTime(name, limit, plan) ->
        let over, failure = expected start plan
        if over <= start + limit then over, failure else start + limit, Some $"{name} was late"
    | Calm plan -> fst (expected start plan), None

let private andThen (next: 'a -> Work<'b>) (first: Work<'a>) : Work<'b> =
    Tasks.AndThen(
        { new Fn<'a, Work<'b>>() with
            member _.Call value = next value
        },
        first
    )
let private orElse (next: string -> Work<Unit>) (first: Work<Unit>) : Work<Unit> =
    Tasks.OnError(
        { new Fn<string, Work<Unit>>() with
            member _.Call problem = next problem
        },
        first
    )

let rec private work (story: string -> unit) plan : Work<Unit> =
    let say line : Work<Unit> =
        Work.Now(fun _ ->
            story line
            Unit())
    // Says that it is over, however it ended.
    let told name (work: Work<Unit>) =
        work
        |> orElse (fun problem -> say $"over {name}" |> andThen (fun _ -> Tasks.Fail problem))
        |> andThen (fun _ -> say $"over {name}")
    match plan with
    | Sleeping time -> Tasks.Sleep(float time)
    | Failing name -> Tasks.Fail $"{name} failed"
    | Opening name ->
        Work.Open(
            (fun _ _ -> task {
                do! Threading.Tasks.Task.Yield()
                story $"open {name}"
                return Result<string, string>.Ok name :> Result<string, string>
            }),
            fun (name: string) -> task {
                do! Threading.Tasks.Task.Yield()
                story $"close {name}"
            }
        )
        |> andThen (fun _ -> Tasks.Succeed(Unit()))
    | Steps plans -> plans |> List.map (work story) |> List.reduce (fun first next -> first |> andThen (fun _ -> next))
    | Together(name, plans) -> Jobs.Together(ElmList<_>.Of [| for plan in plans -> work story plan |]) |> told name
    | InTime(name, limit, plan) -> Jobs.Timeout(int64 limit, $"{name} was late", work story plan) |> told name
    | Calm plan -> work story plan |> orElse (fun _ -> Tasks.Succeed(Unit()))

let private storm seed =
    let story = List<string>()
    let clock = SimulatedClock()
    let plan = Together("0", [ for number in 1..3 -> planned (Random(int seed * 10 + number)) 4 $"0.{number}" ])
    let services = Services.None.With<IClock>(clock).With<Seed>(Seed seed)
    let failure =
        match (Work.Run(work story.Add plan, services)).GetAwaiter().GetResult() with
        | :? Result<string, Unit>.Ok -> None
        | :? Result<string, Unit>.Err as failed -> Some failed.Item0
        | other -> failwith $"{other}"
    plan, (int clock.Now, failure), List.ofSeq story

/// Nothing inside a part is open or goes on once the part is over, and all is closed once.
let private wrong story =
    let step (isOpen, over, problems) (line: string) =
        let words = line.Split ' '
        let name = words[1]
        let isIn (part: string) = name.StartsWith(part + ".")
        let late = over |> List.filter isIn |> List.map (fun part -> $"'{line}' after {part} was over")
        match words[0] with
        | "open" -> name :: isOpen, over, late @ problems
        | "close" when List.contains name isOpen -> List.except [ name ] isOpen, over, late @ problems
        | "close" -> isOpen, over, $"'{line}', and it was not open" :: problems
        | _ ->
            let left =
                isOpen |> List.filter _.StartsWith(name + ".") |> List.map (fun one -> $"{one} open after {name}")
            isOpen, name :: over, left @ late @ problems
    let isOpen, _, problems = story |> List.fold step ([], [], [])
    List.map (fun name -> $"{name} was never closed") isOpen @ problems

[<Fact>]
let ``jobs and time limits in each other end when and how a model says, with nothing left open`` () =
    let runs = [ for seed in 1L .. 500L -> seed, storm seed ]
    let problems = [
        for seed, (plan, outcome, story) in runs do
            if outcome <> expected 0 plan then $"seed {seed}: {outcome}, and not {expected 0 plan}\n{plan}"
            for problem in wrong story do
                $"seed {seed}: {problem}"
            if seed <= 100L && storm seed <> (plan, outcome, story) then $"seed {seed}: another run the second time"
    ]
    Assert.True(problems.IsEmpty, String.Join("\n", $"{problems.Length} problems" :: List.truncate 5 problems))
    // The plans must do something of everything.
    let count wanted = runs |> List.filter (fun (_, (_, outcome, _)) -> wanted outcome) |> List.length
    let good, late = count (snd >> Option.isNone), count (snd >> Option.exists _.EndsWith("late"))
    Assert.True(good > 20 && late > 20 && 500 - good - late > 50, $"{good} good, {late} late")
    Assert.True(runs |> List.sumBy (fun (_, (_, _, story)) -> story.Length) > 5000)

/// Three loops count in shared values what they finished in time and what was late, each at a rate of its own. A fourth
/// compares that with a model at moments of its own, until a job ends them all. The numbers come from the plant.
let private loops =
    """module Main exposing (main)

import Jobs
import Plant
import Process
import Task exposing (Task)


type alias Loop =
    { takes : Int, limit : Int, waits : Int, done : Jobs.Shared Int, late : Jobs.Shared Int }


loop : Task String Loop
loop = do
    takes <- Plant.temperature
    limit <- Plant.temperature
    waits <- Plant.temperature
    done <- Jobs.shared 0
    late <- Jobs.shared 0
    Task.succeed { takes = takes, limit = limit, waits = waits, done = done, late = late }


count : Jobs.Shared Int -> Task x ()
count shared = do
    before <- Jobs.get shared
    Jobs.set shared (before + 1)


work : Loop -> Task String ()
work { takes, limit, waits, done, late } =
    Process.sleep (toFloat takes)
        |> Task.andThen (\_ -> count done)
        |> Jobs.timeout limit "late"
        |> Task.onError (\_ -> count late)
        |> Jobs.repeat waits


{-| Whether it counted what it should have by this time. At the very moment of a change both numbers are right.
-}
agrees : Int -> Loop -> Task x Bool
agrees time { takes, limit, waits, done, late } =
    let
        first =
            min takes limit

        rounds at =
            if at < first then
                0

            else
                1 + (at - first) // (first + waits)

        fits counted other =
            (counted == rounds time || counted == rounds (time - 1)) && other == 0
    in
    if takes < limit then
        Task.map2 fits (Jobs.get done) (Jobs.get late)

    else
        Task.map2 fits (Jobs.get late) (Jobs.get done)


allAgree : Int -> List Loop -> Task x Bool
allAgree time all =
    all
        |> List.map (agrees time)
        |> Task.sequence
        |> Task.map (List.all identity)


watch : Int -> List Loop -> Int -> Task String ()
watch every all time = do
    isRight <- allAgree time all
    if isRight then
        Task.succeed ()

    else
        Plant.setHeater False
    Process.sleep (toFloat every)
    watch every all (time + every)


end : Int -> Task String ()
end time = do
    Process.sleep (toFloat time)
    Task.fail "the end"


main : Task String ()
main = do
    all <- Task.sequence [ loop, loop, loop ]
    every <- Plant.temperature
    time <- Plant.temperature
    Jobs.together (watch every all 0 :: end time :: List.map work all)
        |> Task.onError (\error -> Plant.setHeater (error == "the end"))
    atEnd <- allAgree time all
    Process.sleep 1000000
    later <- allAgree time all
    Plant.setHeater (atEnd && later)
"""

let private loopStorm (image: ElmImage) seed =
    let chance = Random(int seed)
    let numbers = [|
        for _ in 1..10 do
            chance.NextInt64(5_000L, 100_000L)
        chance.NextInt64(500_000L, 1_000_000L)
    |]
    let plant = ControlTests.Pretend(temperatureAt = fun asked -> numbers[asked - 1])
    let services = ControlTests.simulated.With<IClock>(SimulatedClock()).With<Seed>(Seed seed)
    ControlTests.run image services plant (fun _ -> false), List.ofSeq plant.Log

[<Fact>]
let ``loops, time limits and shared values together count what a model says, and nothing goes on after the end`` () =
    let image =
        ControlTests.load (
            ControlTests.buildSources loops "module Tank exposing (tank)\n\n\ntank : Int\ntank =\n    1\n"
        )
    let wrong = [
        for seed in 1L .. 200L do
            match loopStorm image seed with
            | Some 0, [ "heater True"; "heater True" ] -> ()
            | outcome -> $"seed {seed}: {outcome}"
    ]
    Assert.True(wrong.IsEmpty, String.Join("\n", $"{wrong.Length} seeds" :: List.truncate 5 wrong))
