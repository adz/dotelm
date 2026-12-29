/// A queue between processes, in the orders of many seeds.
module Example.Control.Tests.QueueStormTests

open System
open System.Collections.Generic
open DotElm
open DotElm.Core
open DotElm.Control
open Xunit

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
let private all (steps: Work<Unit> list) = steps |> List.reduce (fun first next -> first |> andThen (fun _ -> next))

/// Three processes put numbers in while one takes them out and gives up waiting now and then. Gives what was put in,
/// what came out, and how many the queue says it lost.
let private storm (seed: int64) =
    let chance = Random(int seed)
    let put, taken = List<int * int>(), List<int * int>()
    let mutable lost = 0L
    let mutable isOver = false
    let keep (found: ElmTuple<ElmList<int * int>, int64>) =
        now (fun () ->
            taken.AddRange(found.Item0.ToArray())
            lost <- lost + found.Item1
            Unit())
    let puts (queue: Queue<int * int>) owner =
        all [
            for number in 1..8 do
                sleep (float (chance.Next 4))
                now (fun () ->
                    put.Add(owner, number)
                    Unit())
                Jobs.Put(queue, (owner, number))
        ]
    let rec takes (queue: Queue<int * int>) () : Work<Unit> =
        let found = Jobs.Timeout(1L + int64 (chance.Next 3), "nothing yet", Jobs.Take queue) |> andThen keep
        let found =
            Tasks.OnError(
                { new Fn<string, Work<Unit>>() with
                    member _.Call _ = now Unit
                },
                found
            )
        sleep (float (chance.Next 8))
        |> andThen (fun _ -> found)
        |> andThen (fun _ -> if isOver then now Unit else takes queue ())
    let work =
        Jobs.Queue(int64 (chance.Next(1, 6)))
        |> andThen (fun queue ->
            let putting =
                Jobs.Together(ElmList<_>.Of [| for owner in 1..3 -> puts queue owner |])
                |> andThen (fun _ -> sleep 20.)
                |> andThen (fun _ ->
                    now (fun () ->
                        isOver <- true
                        Unit()))
            Jobs.Together(ElmList<_>.Of [| putting; takes queue () |]))
    let services = Services.None.With<IClock>(SimulatedClock()).With<Seed>(Seed seed)
    match (Work.Run(work, services)).GetAwaiter().GetResult() with
    | :? Result<string, Unit>.Ok -> List.ofSeq put, List.ofSeq taken, lost
    | _ -> failwith "The storm failed."

[<Fact>]
let ``every number that was put in comes out once, or is counted as lost`` () =
    let mutable losses = 0L
    let wrong = [
        for seed in 1L .. 500L do
            let put, taken, lost = storm seed
            losses <- losses + lost
            if (List.distinct taken).Length <> taken.Length then $"seed {seed}: one came out twice"
            if int64 taken.Length + lost <> int64 put.Length then
                $"seed {seed}: {put.Length} in, {taken.Length} out, {lost} lost"
            for owner in 1..3 do
                let own = [
                    for from, number in taken do
                        if from = owner then number
                ]
                if own <> List.sort own then $"seed {seed}: {owner} is out of order"
    ]
    if not wrong.IsEmpty then
        let first = String.concat "\n" (List.truncate 10 wrong)
        failwith $"{wrong.Length} are wrong:\n{first}"
    Assert.True(losses > 0L, "The queue was never full.")

/// The value comes at the same moment at which the taker gives up, in the orders of many seeds.
[<Fact>]
let ``a value that comes just when the taker gives up is never lost`` () =
    let calm (work: Work<Unit>) : Work<Unit> =
        Tasks.OnError(
            { new Fn<string, Work<Unit>>() with
                member _.Call _ = now Unit
            },
            work
        )
    let outcome (seed: int64) =
        let first, second = ref 0, ref 0
        let take keep (queue: Queue<int>) =
            Jobs.Timeout(5L, "late", Jobs.Take queue)
            |> andThen (fun (found: ElmTuple<ElmList<int>, int64>) ->
                now (fun () ->
                    keep (found.Item0.ToArray().Length)
                    Unit()))
            |> calm
        let work =
            Jobs.Queue 3L
            |> andThen (fun queue ->
                let takes =
                    all [
                        take (fun found -> first.Value <- found) queue
                        sleep 20.
                        take (fun found -> second.Value <- found) queue
                    ]
                let puts = sleep 5. |> andThen (fun _ -> Jobs.Put(queue, 1))
                Jobs.Together(ElmList<_>.Of [| takes; puts |]))
        let services = Services.None.With<IClock>(SimulatedClock()).With<Seed>(Seed seed)
        (Work.Run(work, services)).GetAwaiter().GetResult() |> ignore
        first.Value, second.Value
    let outcomes = [ 1L .. 300L ] |> List.map outcome
    Assert.All(outcomes, (fun (first, second) -> Assert.Equal(1, first + second)))
    // Otherwise the test never met the moment that it is about.
    Assert.Contains((1, 0), outcomes)
    Assert.Contains((0, 1), outcomes)

[<Theory; InlineData false; InlineData true>]
let ``the clock stands still during a calculation, also while work that was left behind still waits`` (seeded: bool) =
    let clock = SimulatedClock()
    let services = Services.None.With<IClock> clock
    let services = if seeded then services.With<Seed>(Seed 1L) else services
    let slow: Work<Unit> = Work<_>(Flows.Unstoppable((sleep 1000.).Flow))
    let calculation: Work<Unit> =
        Flows.Calculate(fun () ->
            Threading.Thread.Sleep 50
            Unit())
    let work: Work<string> =
        Work<_>(
            Flows.Within(10., 0., slow)
            |> Axial.Flow.bind (fun left ->
                Flows.Within(5., 0., calculation)
                |> Axial.Flow.map (fun calculated -> $"{left.IsNone} {calculated.IsSome} {(clock :> IClock).Passed}"))
        )
    match (Work.Run(work, services)).GetAwaiter().GetResult() with
    | :? Result<string, string>.Ok as told -> Assert.Equal("True True 10", told.Item0)
    | other -> failwith $"It failed: {other}"
