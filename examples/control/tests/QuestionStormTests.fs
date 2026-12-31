/// Questions to slow devices, in the orders of many seeds: late answers, faults, devices that do not stop at once, and
/// questions that are given up for a new one.
module Example.Control.Tests.QuestionStormTests

open System
open System.Collections.Generic
open Axial
open DotElm
open DotElm.Control
open DotElm.Core
open DotElm.Tests.Libraries
open Example.Control.Tests.ControlTests
open Xunit

type private Work<'a> = DotElm.Core.Task<string, 'a>
type private Answered = Maybe<DotElm.Core.Result<string, int64>>

let private fn (call: 'a -> 'b) =
    { new Fn<'a, 'b>() with
        member _.Call value = call value
    }
let private andThen (next: 'a -> Work<'b>) (first: Work<'a>) : Work<'b> = Tasks.AndThen(fn next, first)

/// What the logic remembers of one place: the number of its question, and when to give up.
type private Asking = { Number: int64; Until: float }
type private Inputs = { Now: float; Answers: Answered list }

/// Asks again once an answer came, or when none did in time. Gives the places to ask, with a new number for each.
let private scan (patience: float) (inputs: Inputs) (state: Asking list) =
    let next place (asking: Asking) (answer: Answered) =
        if inputs.Now >= asking.Until || answer :? Maybe<DotElm.Core.Result<string, int64>>.Just then
            let asked = { Number = asking.Number + 1L; Until = inputs.Now + patience }
            asked, Some(place, asked.Number)
        else
            asking, None
    let found = List.mapi2 next state inputs.Answers
    ElmTuple<_, _>(List.map fst found, List.choose snd found)

/// Does the work with a clock of its own, in the order that the seed decides.
let private finish (seed: int64) (work: Work<Unit>) =
    let quiet =
        { new IFaults with
            member _.Tell _ = Flow.succeed ()
        }
    let services =
        Services.None
            .With<IClock>(SimulatedClock())
            .With<Seed>(Seed seed)
            .With<IRecordings>(Recordings())
            .With<IFaults>(quiet)
    match (Work.Run(work, services)).GetAwaiter().GetResult() with
    | :? DotElm.Core.Result<string, Unit>.Ok -> ()
    | _ -> failwith "The loop failed."

/// Runs a loop with some places for questions, and stops it after so many milliseconds.
let private loop
    (seed: int64)
    places
    patience
    length
    (device: int -> int64 -> Work<int64>)
    (seen: int -> int64 -> unit)
    =
    let place = Questions.Question<int64, string>()
    let looping (places: Question<int64> list) =
        let answers = places |> Flow.traverse (fun place -> (Questions.Answer place).Flow)
        let read = flow {
            let! now = (Questions.Now(): Work<int64>).Flow
            let! answers = answers
            answers
            |> List.iteri (fun place answer ->
                match answer with
                | :? Maybe<DotElm.Core.Result<string, int64>>.Just as answer ->
                    match answer.Item0 with
                    | :? DotElm.Core.Result<string, int64>.Ok as good -> seen place good.Item0
                    | _ -> seen place -1L
                | _ -> ())
            return { Now = float now; Answers = answers }
        }
        let write (asks: (int * int64) list) : Work<Unit> =
            Work<_>(
                asks
                |> Flow.traverse (fun (place, number) -> (Questions.Ask(places[place], device place number)).Flow)
                |> Flow.map (fun _ -> Unit())
            )
        Loop.Run(
            fn (fun _ -> ElmList<(int * int64) list>.Empty),
            10L,
            0L,
            1000L,
            Work<_>(read),
            0L,
            [],
            fn (fun inputs -> fn (scan patience inputs)),
            [ for _ in places -> { Number = 0L; Until = 0. } ],
            fn write
        )
    let work =
        Work<_>([ for _ in 1..places -> place ] |> Flow.traverse _.Flow)
        |> andThen (fun places -> (Tasks.Spawn(looping places): Work<Process>))
        |> andThen (fun running ->
            (Tasks.Sleep length: Work<Unit>) |> andThen (fun _ -> Tasks.Kill running: Work<Unit>))
    finish seed work

let private storm (seed: int64) =
    let chance = Random(int seed)
    let story, wrong = List<string>(), List<string>()
    let inside, given = Array.zeroCreate 3, Array.create 3 0L
    let device place number : Work<int64> =
        let wait = Flow.sleep (TimeSpan.FromMilliseconds(float (chance.Next 80)))
        let kind = chance.Next 10
        let left () =
            Flow.sync (fun () ->
                inside[place] <- inside[place] - 1
                story.Add $"{place} ends {number}")
        let answering = flow {
            inside[place] <- inside[place] + 1
            if inside[place] > 1 then wrong.Add $"device {place} was asked {number} before the last question had ended"
            // Some do not stop when they are told to.
            do! if kind < 2 then Flows.Unstoppable wait else wait
            if kind = 2 then return! Flow.fail "gone"
            if kind = 3 then failwith "a mistake"
            return number
        }
        Work<_>(answering |> Flow.ensuring (Flow.delay left))
    let seen place number =
        story.Add $"{place} answers {number}"
        if number >= 0L then
            if number <= given[place] then wrong.Add $"{place} answered {number} after {given[place]}"
            given[place] <- number
    loop seed 3 40. 2000. device seen
    if Array.sum inside <> 0 then wrong.Add "a question went on after the loop had ended"
    List.ofSeq wrong, List.ofSeq story

[<Fact>]
let ``each device has one question at a time, each answer comes once, and a seed repeats it all`` () =
    let runs = [ 1L .. 100L ] |> sideBySide (fun seed -> seed, storm seed)
    let wrong = [
        for seed, (found, _) in runs do
            for one in found -> $"seed {seed}: {one}"
    ]
    Assert.True(wrong.IsEmpty, String.Join("\n", List.truncate 12 wrong))
    let count (word: string) =
        runs |> List.sumBy (fun (_, (_, story)) -> story |> List.filter _.Contains(word) |> List.length)
    let answers, failures, ends = count "answers", count "answers -1", count "ends"
    // Those without an answer were given up for another.
    Assert.True(
        answers > 5000 && failures > 1000 && ends - answers > 3000,
        $"{answers} answers, {failures} failures, {ends} ends"
    )
    // Where a run first differs from the one before it with the same seed.
    let difference (seed, (_, story)) =
        let _, again = storm seed
        if again <> story then
            let same = Seq.zip story again |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length
            let after = List.skip same >> List.truncate 3
            Some $"seed {seed}, line {same} of {story.Length}: {after story} and {after again}"
        else
            None
    let differing = runs |> sideBySide difference |> List.choose id
    Assert.True(differing.IsEmpty, String.Join("\n", List.truncate 5 differing))

/// The memory in use is that of all tests, so this one runs while no other does.
[<CollectionDefinition("Memory in use", DisableParallelization = true)>]
type MemoryInUse() = class end

[<Collection "Memory in use">]
type QuestionMemoryTests() =
    [<Fact>]
    member _.``a device that never answers costs no memory, however often it is asked``() =
        let used = List<int64>()
        let device _ number : Work<int64> =
            if number % 5000L = 0L then used.Add(GC.GetTotalMemory true)
            // Much later than the loop waits. A simulated run remembers each wait until it is due, so not hours.
            Work<_>(Flow.sleep (TimeSpan.FromMilliseconds 100.) |> Flow.map (fun () -> number))
        loop 1L 1 20. 420_000. device (fun _ number -> failwith $"{number} was answered")
        let numbers = String.Join(", ", used)
        Assert.True(used.Count >= 4, numbers)
        // What the old questions leave behind would be over two megabytes.
        Assert.True(used[3] - used[1] < 1_000_000L, numbers)
