/// Many visitors at once, some of whom leave, with answers that wait, fail or have a fault, and a server that is
/// stopped halfway, in the orders of many seeds.
module DotElm.Tests.WebStormTests

open System
open System.Collections.Generic
open Axial
open DotElm
open DotElm.Core
open DotElm.Web
open Xunit

type private Work<'a> = DotElm.Core.Task<string, 'a>
type private Pair = ElmTuple<string, string>
type private Parts = ElmTuple<int64, ElmList<Pair>, string>
type private Answering = DotElm.Core.Task<DotElm.Core.Never, Parts>

/// How a visit ended.
type private Outcome =
    | Answered of status: int * body: string
    | Left

/// Someone who asks at a moment, and waits for so long.
type private Visitor = { Number: int; Arrives: float; Patience: float }

/// The network's side of a server. When it is closed nobody comes in any more, and it waits a while for the answers
/// under way, as the real one does.
type private Visitors(coming: Visitor list, outcomes: Dictionary<int, Outcome>, faults: List<string>) =
    let mutable isOpen = true
    let mutable inside = 0
    let mutable cutOff = 0
    member _.CutOff = cutOff
    interface IListen with
        member _.IsSimulated = true
        member _.Fault what = Flow.sync (fun () -> faults.Add what)
        member _.At(_, _, answer) = flow {
            let! clock = Clock.service
            let visit visitor = flow {
                do! Flow.sleep (TimeSpan.FromMilliseconds visitor.Arrives)
                if isOpen then
                    inside <- inside + 1
                    let request = { Method = "GET"; Target = $"/{visitor.Number}"; Headers = []; Body = "" }
                    let! outcome =
                        answer request
                        |> Flow.map (fun found -> Answered(found.Status, found.Body))
                        |> Flow.mapError Axial.Never.absurd
                        |> Flow.timeout (TimeSpan.FromMilliseconds visitor.Patience) ()
                        |> Flow.recover (fun () -> Flow.succeed Left)
                    outcomes.Add(visitor.Number, outcome)
                    inside <- inside - 1
            }
            for visitor in coming do
                do! Flow.sync (fun () -> visit visitor |> Flow.withClock clock |> Flow.startTask () |> ignore)
            let rec emptied waited = flow {
                if inside > 0 then
                    if waited >= 5000 then
                        cutOff <- cutOff + inside
                    else
                        do! Flow.sleep (TimeSpan.FromMilliseconds 1.)
                        return! emptied (waited + 1)
            }
            let close () = flow {
                isOpen <- false
                return! emptied 0
            }
            do! Flow.scopeResource (Resource.create (Flow.succeed ()) close)
        }

let private fn (call: 'a -> 'b) =
    { new Fn<'a, 'b>() with
        member _.Call value = call value
    }
let private andThen (next: 'a -> Work<'b>) (first: Work<'a>) : Work<'b> = Tasks.AndThen(fn next, first)
let private now (work: unit -> 'a) : Work<'a> = Work.Now(fun _ -> work ())
let private sleep milliseconds : Work<Unit> = Tasks.Sleep milliseconds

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

/// What the seed chooses before a run.
type private Plan = {
    Coming: Visitor list
    Faulty: Set<int>
    /// How long each answer waits before and after it opens a file.
    Waits: (float * float) list
    StopAt: float
    /// Whether the whole program ends, and not only the server.
    IsProgramOver: bool
}

type private Story = { Plan: Plan; Lines: string list; Outcomes: Map<int, Outcome>; Faults: string list; CutOff: int }

let private Visits = 12

let private planned (chance: Random) =
    // Now and then one takes longer than a stopped server waits.
    let wait () = if chance.Next 25 = 0 then 30_000. else float (chance.Next 15)
    {
        Coming = [
            for number in 1..Visits ->
                {
                    Number = number
                    Arrives = float (chance.Next 30)
                    Patience = if chance.Next 4 = 0 then float (1 + chance.Next 10) else 60_000.
                }
        ]
        Faulty =
            set [
                for number in 1..Visits do
                    if chance.Next 6 = 0 then number
            ]
        Waits = [ for _ in 0..Visits -> wait (), wait () ]
        StopAt = if chance.Next 2 = 0 then float (chance.Next 45) else 200.
        IsProgramOver = chance.Next 3 = 0
    }

/// The server answers until it is stopped, in half of the seeds while visitors still come.
let private storm (seed: int64) =
    let plan = planned (Random(int seed))
    let lines, outcomes, faults = List<string>(), Dictionary<int, Outcome>(), List<string>()
    let answer (target: string) : Answering =
        let number = int (target.Substring 1)
        let first, second = plan.Waits[number]
        let work =
            opening lines.Add $"{number} database"
            |> andThen (fun _ -> sleep first)
            |> andThen (fun _ ->
                if plan.Faulty.Contains number then failwith "a mistake" else opening lines.Add $"{number} file")
            |> andThen (fun _ -> sleep second)
            |> andThen (fun _ -> now (fun () -> Parts(200L, ElmList<Pair>.Empty, $"for {number}")))
        Tasks.OnError(fn (fun (problem: string) -> failwith problem), work)
    let visitors = Visitors(plan.Coming, outcomes, faults)
    let serving =
        Raw.Serve("127.0.0.1", 8080L, fn (fun _ -> fn (fun target -> fn (fun _ -> fn (fun _ -> answer target)))))
    let stopped () =
        lines.Add "stopped"
        Unit()
    let finish (server: Process) =
        if plan.IsProgramOver then
            now Unit
        else
            (Tasks.Kill server: Work<Unit>) |> andThen (fun _ -> now stopped) |> andThen (fun _ -> sleep 40_000.)
    let work =
        (Tasks.Spawn serving: Work<Process>)
        |> andThen (fun server -> sleep plan.StopAt |> andThen (fun _ -> finish server))
    let services = Services.None.With<IClock>(SimulatedClock()).With<Seed>(Seed seed).With<IListen> visitors
    match (Work.Run(work, services)).GetAwaiter().GetResult() with
    | :? Result<string, Unit>.Ok -> ()
    | _ -> failwith "The storm failed."
    {
        Plan = plan
        Lines = List.ofSeq lines
        Outcomes = outcomes |> Seq.map (fun pair -> pair.Key, pair.Value) |> Map.ofSeq
        Faults = List.ofSeq faults
        CutOff = visitors.CutOff
    }

let private problems (story: Story) = [
    // Those whose answer takes longer than a stopped server waits.
    let isSlow number = fst story.Plan.Waits[number] + snd story.Plan.Waits[number] > 1000.
    if story.CutOff > 0 then $"{story.CutOff} waited in vain when the server stopped"
    for KeyValue(number, outcome) in story.Outcomes do
        match outcome with
        | Answered(200, body) when body = $"for {number}" && not (story.Plan.Faulty.Contains number) -> ()
        | Answered(500, "") when story.Plan.Faulty.Contains number -> ()
        | Answered(503, "") when
            story.Plan.IsProgramOver
            || isSlow number
            || (story.Plan.Coming |> List.find (fun visitor -> visitor.Number = number)).Arrives >= story.Plan.StopAt
            ->
            ()
        | Left -> ()
        | other -> $"visitor {number} got {other}"
    for number in story.Plan.Faulty do
        let told = story.Faults |> List.filter _.StartsWith($"GET /{number}:") |> List.length
        if told > 1 then $"the fault of {number} was told {told} times"
        if told = 0 && story.Outcomes |> Map.tryFind number = Some(Answered(500, "")) then
            $"nobody was told of the fault of {number}"
    for name in
        story.Lines |> List.choose (fun line -> if line.StartsWith "open " then Some(line.Substring 5) else None) do
        let closed = story.Lines |> List.filter ((=) $"close {name}") |> List.length
        if closed <> 1 then $"{name} was closed {closed} times"
    if not story.Plan.IsProgramOver && List.last story.Lines <> "stopped" then "something went on after the stop"
]

[<Fact>]
let ``in 500 storms every visitor gets their own answer, and a stopped server leaves nobody waiting`` () =
    let stories = [ for seed in 1L .. 500L -> seed, storm seed ]
    let wrong = [
        for seed, story in stories do
            for problem in problems story -> $"seed {seed}: {problem}"
    ]
    Assert.True(
        wrong.IsEmpty,
        wrong
        |> List.groupBy (fun line -> line.Substring(line.IndexOf ": "))
        |> List.map (fun (kind, all) -> $"{all.Length} times{kind}, first {all.Head}")
        |> List.truncate 12
        |> String.concat "\n"
    )
    // The scenario must do something of each kind.
    let count kind = stories |> List.sumBy (fun (_, story) -> story.Outcomes |> Map.filter (fun _ -> kind) |> Map.count)
    Assert.True(
        count (function
            | Answered(200, _) -> true
            | _ -> false) > 2000
    )
    Assert.True(
        count (function
            | Answered(500, _) -> true
            | _ -> false) > 400
    )
    Assert.True(
        count (function
            | Answered(503, _) -> true
            | _ -> false) > 500
    )
    Assert.True(count _.IsLeft > 700)
    let changed = [
        for seed, story in List.truncate 100 stories do
            if storm seed <> story then seed
    ]
    Assert.Empty changed
