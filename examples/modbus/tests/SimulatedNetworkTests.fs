/// A line to a device that breaks at any moment, in the orders of many seeds.
module Example.Modbus.SimulatedNetworkTests

open System
open System.Collections.Generic
open Axial.Network
open DotElm
open DotElm.Connection
open DotElm.Core
open Xunit

type private Work<'a> = DotElm.Core.Task<string, 'a>

let private andThen (next: 'a -> Work<'b>) (first: Work<'a>) : Work<'b> =
    Tasks.AndThen(
        { new Fn<'a, Work<'b>>() with
            member _.Call value = next value
        },
        first
    )

/// A tank that gets one litre with each request, and answers with how much is in it.
type private Tank() =
    let mutable litres = 0
    member _.Litres = litres
    member _.Answer(_: byte array) =
        litres <- litres + 1
        [| 1uy; byte litres; 255uy |]

/// Asks once, with a second of patience. Gives the answer or the failure, what the tank got, the story, and in how many
/// pieces the answer came.
let private asked isUnreliable (seed: int64) =
    let power = Power(Seed(-seed))
    let network = SimulatedNetwork power
    let tank = Tank()
    network.Add("tank", 502, tank.Answer)
    network.Unreliable <- isUnreliable
    let services = Services.None.With<IClock>(SimulatedClock()).With<Seed>(Seed seed).With<INetwork>(network)
    let counted = ref 0
    let rec whole (received: int64 list) line : Work<int64 list> =
        if List.contains 255L received then
            Tasks.Succeed received
        else
            Raw.Receive(1000L, line)
            |> andThen (fun more ->
                counted.Value <- counted.Value + 1
                whole (received @ List.ofArray (more.ToArray())) line)
    let work =
        Raw.Tcp("tank", 502L, 1000L)
        |> andThen (fun line -> Raw.Send(1000L, ElmList<int64>.Of [| 7L |], line) |> andThen (fun _ -> whole [] line))
    let answer =
        match (Work.Run(work, services)).GetAwaiter().GetResult() with
        | :? Result<string, int64 list>.Ok as good -> Ok good.Item0
        | :? Result<string, int64 list>.Err as bad -> Error bad.Item0
        | other -> failwith $"{other}"
    answer, tank.Litres, List.ofSeq power.Story, counted.Value

[<Fact>]
let ``a line that is not unreliable always brings the answer`` () =
    for seed in 1L .. 50L do
        Assert.Equal((Ok [ 1L; 1L; 255L ], 1, [ "tank:502 gets 1 bytes" ], 1), asked false seed)

[<Fact>]
let ``an unreliable line does everything that a real one does`` () =
    let runs = [ for seed in 1L .. 300L -> asked true seed ]
    let has answer litres (line: string) =
        runs
        |> List.exists (fun (found, got, story, _) ->
            found = answer && got = litres && List.exists (fun (one: string) -> one.Contains line) story)
    Assert.True(has (Ok [ 1L; 1L; 255L ]) 1 "gets 1 bytes", "It never went well.")
    Assert.True(
        has (Error "the other side closed the connection") 0 "before tank:502 gets anything",
        "never lost before"
    )
    // The program can't tell these two from the one above by the failure alone.
    Assert.True(has (Error "the other side closed the connection") 1 "before tank:502 answers", "never lost after")
    Assert.True(has (Error "nothing came of it in time") 1 "comes late", "never late")
    Assert.True(runs |> List.exists (fun (_, _, _, pieces) -> pieces = 2), "never in two pieces")
    Assert.All(
        runs,
        (fun (answer, _, _, _) -> if answer <> Ok [ 1L; 1L; 255L ] then Assert.True(Result.isError answer))
    )

[<Fact>]
let ``the same seed gives the same run`` () =
    let runs () = [ for seed in 1L .. 100L -> asked true seed ]
    Assert.Equal<_ list>(runs (), runs ())

[<Fact>]
let ``nothing answers at an address without a device`` () =
    let services =
        Services.None
            .With<IClock>(SimulatedClock())
            .With<Seed>(Seed 1L)
            .With<INetwork>(SimulatedNetwork(Power(Seed 1L)))
    match (Work.Run(Raw.Tcp("nobody", 1L, 1000L), services)).GetAwaiter().GetResult() with
    | :? Result<string, Line>.Err as failed -> Assert.Equal("nothing accepts a connection there", failed.Item0)
    | _ -> failwith "Something answered."

/// Asks five questions one after the other on a connection that is kept. The answer to a question is its number.
let private askedInTurn seed =
    let power = Power(Seed(-seed))
    let network = SimulatedNetwork power
    network.Add("echo", 1, (fun bytes -> [| yield! bytes; 255uy |]))
    network.Unreliable <- true
    // Nothing real is open in it, and to close it would wait for a run that is over.
    let kept = new KeptConnections(network)
    let meaning (bytes: byte array) =
        if Array.last bytes = 255uy then Some(Microsoft.FSharp.Core.Result.Ok(int64 bytes[0])) else None
    let question number : Work<int64> =
        (kept :> IKept).Ask("echo", 1, TimeSpan.FromSeconds 1., [| byte number |], meaning)
        |> Axial.Flow.recover (fun _ -> Axial.Flow.succeed 0L)
        |> DotElm.Core.Task<string, int64>
    let rec ask answers number : Work<int64 list> =
        if number > 5 then
            Tasks.Succeed(List.rev answers)
        else
            question number |> andThen (fun answer -> ask (answer :: answers) (number + 1))
    let services = Services.None.With<IClock>(SimulatedClock()).With<Seed>(Seed seed)
    match (Work.Run(ask [] 1, services)).GetAwaiter().GetResult() with
    | :? Result<string, int64 list>.Ok as good -> good.Item0, String.concat "\n" power.Story
    | other -> failwith $"{other}"

[<Fact>]
let ``a late answer is never taken for the one to the next question`` () =
    let runs = [ for seed in 1L .. 300L -> askedInTurn seed ]
    for answers, story in runs do
        let wrong =
            answers |> List.indexed |> List.exists (fun (index, answer) -> answer <> 0L && answer <> int64 index + 1L)
        Assert.False(wrong, $"{answers}\n{story}")
    // An answer after a failure shows that the connection is made again.
    Assert.Contains(
        runs,
        fun (answers, _) -> answers |> List.pairwise |> List.exists (fun (one, next) -> one = 0L && next > 0L)
    )

/// Three askers share a connection that is kept. Each has questions with numbers of its own, and gives some of them up
/// from outside: while it waits for its turn, for the connection or for the answer.
let private askedAtOnce seed =
    let chance = Random(int seed)
    let power = Power(Seed(-seed))
    let network = SimulatedNetwork power
    network.Add("echo", 1, (fun bytes -> [| yield! bytes; 255uy |]))
    network.Unreliable <- true
    let kept = new KeptConnections(network)
    let story = List<string>()
    let meaning (bytes: byte array) =
        if Array.last bytes = 255uy then Some(Microsoft.FSharp.Core.Result.Ok(int64 bytes[0])) else None
    let question (number: int) : Work<unit> =
        let asking: Work<int64> =
            (kept :> IKept).Ask("echo", 1, TimeSpan.FromSeconds 1., [| byte number |], meaning)
            |> Axial.Flow.recover (fun _ -> Axial.Flow.succeed 0L)
            |> DotElm.Core.Task<string, int64>
        let limit = if chance.Next 3 = 0 then float (chance.Next 1500) else 60_000.
        Flows.Within(limit, 5000., asking)
        |> Axial.Flow.map (function
            | ValueSome answer -> story.Add $"{number}: {answer}"
            | ValueNone -> story.Add $"{number}: given up")
        |> DotElm.Core.Task<string, unit>
    let rec asker first number : Work<Unit> =
        if number > 6 then
            Tasks.Succeed(Unit())
        else
            question (first + number) |> andThen (fun () -> asker first (number + 1))
    let services = Services.None.With<IClock>(SimulatedClock()).With<Seed>(Seed seed)
    match (Work.Run(Flows.Together [ asker 0 1; asker 10 1; asker 20 1 ], services)).GetAwaiter().GetResult() with
    | :? Result<string, Unit>.Ok -> List.ofSeq story, String.concat "\n" power.Story
    | other -> failwith $"{other}"

[<Fact>]
let ``askers that share a connection get their own answers, whoever gives up, and none waits for ever`` () =
    let runs = [ for seed in 1L .. 300L -> seed, askedAtOnce seed ]
    for seed, (answers, story) in runs do
        Assert.Equal(18, answers.Length)
        for line in answers do
            let number, answer = line.Split ": " |> fun parts -> parts[0], parts[1]
            Assert.True(
                (answer = number || answer = "0" || answer = "given up"),
                $"seed {seed}: question {line}\n{story}"
            )
    let count (text: string) =
        runs |> List.sumBy (fun (_, (answers, _)) -> answers |> List.filter _.EndsWith(text) |> List.length)
    let givenUp, failed = count ": given up", count ": 0"
    Assert.True(givenUp > 300 && failed > 300 && 5400 - givenUp - failed > 2000, $"{givenUp} given up, {failed} failed")
    // Where a run first differs from the one before it with the same seed.
    let differing = [
        for seed, (answers, story) in runs |> List.truncate 300 do
            let answersAgain, storyAgain = askedAtOnce seed
            let whole answers (story: string) = answers @ List.ofArray (story.Split '\n')
            let one, other = whole answers story, whole answersAgain storyAgain
            if one <> other then
                let same = Seq.zip one other |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length
                let after = List.skip same >> List.truncate 3
                $"seed {seed}, line {same}: {after one} and {after other}"
    ]
    Assert.True(differing.IsEmpty, String.Join("\n", $"{differing.Length} differ" :: List.truncate 6 differing))
