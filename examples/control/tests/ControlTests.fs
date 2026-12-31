/// The tank's program against a pretend plant: whatever goes wrong, the outputs end up safe.
[<Xunit.Collection "real time">]
module Example.Control.Tests.ControlTests

open System
open System.Collections.Concurrent
open System.IO
open System.Text
open System.Threading
open Axial
open DotElm.Control
open Equipment
open DotElm
open DotElm.Core
open DotElm.Tests
open DotElm.Tests.Libraries
open Xunit

/// These wait for real time, or read what is written to the console, of which there is one. So each runs alone, after
/// the ones with a clock of their own. Of those only LogicTests reads the console.
[<CollectionDefinition("real time", DisableParallelization = true)>]
type RealTime() = class end

let private template = Path.Combine(root, "templates", "control")

let internal buildSources (main: string) (tank: string) =
    let folders = [ Path.Combine(template, "plant"); Path.Combine(root, "examples/control/tests/settings-library") ]
    let code = [ typeof<Plant>.Assembly; typeof<SettingsPlant>.Assembly ]
    programWith (withLibraries folders code) [ source "Main" main; source "Tank" tank ] "Main.main"
    |> Result.defaultWith (DotElm.Cli.Diagnostics.text >> failwith)

/// The example, but ending at a fault unless a test says otherwise.
let private build (change: string -> string) =
    let ending (text: string) = text.Replace("retry = 1000", "retry = 0")
    let text name = change (ending (File.ReadAllText(Path.Combine(template, "src", name + ".elm"))))
    buildSources (text "Main") (text "Tank")

let internal load (bytes: byte array) = Host.Load(new MemoryStream(bytes))
let private tank = lazy (load (build id))
/// A slow computer does not end this one with a fault.
let private patientTank = lazy (load (build _.Replace("limit = 50", "limit = 5000")))

/// Fills by one and warms by one with every scan, so that after 50 scans both outputs are on.
/// `wire` is how many milliseconds a write of the heater is on its way. Nothing can call it back.
type internal Pretend
    (
        ?read: int -> Flow<World, string, unit>,
        ?write: int -> Flow<World, string, unit>,
        ?wire: int -> int,
        ?asked: int -> Flow<World, string, unit>,
        ?oneLine: bool,
        ?inletSet: bool -> unit,
        ?filled: int64,
        ?temperatureAt: int -> int64,
        ?recipeAt: int -> int64,
        ?settingsAt: int -> int64 * int64
    ) =
    let mutable reads, writes, temperature, heater, inlet = 0, 0, 10L, true, true
    let mutable level = defaultArg filled 0L
    let mutable attempts = 0
    let mutable isTaken = 0
    /// Waits by the program's clock. With a lock of .NET's a simulated run takes real time and its order is chance.
    let rec turn () = flow {
        if Interlocked.Exchange(&isTaken, 1) = 1 then
            do! Flow.sleep (TimeSpan.FromMilliseconds 1.)
            do! turn ()
    }
    let onLine (work: Flow<World, string, 'A>) : Flow<World, string, 'A> =
        if defaultArg oneLine false then
            turn () |> Flow.bind (fun () -> work |> Flow.ensuring (Flow.sync (fun () -> Volatile.Write(&isTaken, 0))))
        else
            work
    let doing (work: (int -> Flow<World, string, unit>) option) count =
        match work with
        | Some work -> work count
        | None -> Flow.succeed ()
    member val Log = ConcurrentQueue<string>()
    member _.Safe = not heater && not inlet
    member _.Reads = reads
    member _.Writes = writes
    /// Done when the last write that took its time has reached the equipment.
    member val Arrival = Threading.Tasks.Task.CompletedTask with get, set
    member _.Level = level
    interface IPlant with
        member _.Level = flow {
            reads <- reads + 1
            do! doing read reads
            level <- level + (if inlet then 1L else 0L)
            return level
        }
        member _.Temperature =
            onLine
            <| flow {
                attempts <- attempts + 1
                do! doing asked attempts
                match temperatureAt with
                | Some at -> return at attempts
                | None ->
                    temperature <- temperature + (if heater then 1L else 0L)
                    return temperature
            }
        member this.SetHeater on =
            onLine
            <| flow {
                writes <- writes + 1
                do! doing write writes
                let arrive () =
                    heater <- on
                    this.Log.Enqueue $"heater {on}"
                match wire with
                | Some wire when wire writes > 0 ->
                    let arrival = Threading.Tasks.Task.Delay(wire writes).ContinueWith(fun _ -> arrive ())
                    this.Arrival <- arrival
                    do! Flow.fromTask (fun stop -> task { do! arrival.WaitAsync stop })
                | _ -> arrive ()
            }
        member _.SetInlet on = flow {
            inlet <- on
            Option.iter (fun set -> set on) inletSet
        }
    interface ISettingsPlant with
        member _.Limits = flow {
            return
                match settingsAt with
                | Some at -> at attempts
                | None -> 55L, 60L
        }
        member _.Recipe = flow {
            return
                match recipeAt with
                | Some at -> at attempts
                | None -> 50L
        }

/// What programs save, in the order in which they do.
type internal Recordings(?fail: string) =
    member val Saved = ConcurrentQueue<string>()
    interface IRecordings with
        member this.Save(name, text) = flow {
            match fail with
            | Some reason -> return! Flow.fail reason
            | None ->
                this.Saved.Enqueue text
                return name
        }
/// What loops that go on say about faults.
type internal Faults() =
    member val Told = ConcurrentQueue<string>()
    interface IFaults with
        member this.Tell message = Flow.sync (fun () -> this.Told.Enqueue message)

let private silent = Services.None.With<IFaults>(Faults())
let private noRecordings = silent.With<IRecordings>(Recordings())
let internal simulated = noRecordings.With<DotElm.Core.IClock>(SimulatedClock())

let internal run (image: ElmImage) (services: Services) (plant: Pretend) stopAfter =
    use stop = new CancellationTokenSource()
    let services = services.With<IPlant>(plant).With<ISettingsPlant>(plant)
    let stopped = obj ()
    let isOver = ref false
    // A call of the timer can still come after the timer is disposed of.
    let look _ = lock stopped (fun () -> if not isOver.Value && stopAfter plant then stop.Cancel())
    use _ = new Timer(look, null, TimeSpan.Zero, TimeSpan.FromMilliseconds 1.)
    use _ =
        { new IDisposable with
            member _.Dispose() = lock stopped (fun () -> isOver.Value <- true)
        }
    use errors = new StringWriter()
    try
        let work = Host.Run(image, services, stop.Token)
        Some(work.WaitAsync(TimeSpan.FromSeconds 30.).GetAwaiter().GetResult())
    with :? OperationCanceledException ->
        None

let internal never (_: Pretend) = false
let internal slow milliseconds : Flow<World, string, unit> =
    Flow.sleep (TimeSpan.FromMilliseconds(float (milliseconds: int)))

[<Fact>]
let ``outputs are safe before the first scan, and after a failing one`` () =
    let plant = Pretend(read = fun count -> if count = 50 then Flow.fail "no answer" else Flow.succeed ())
    Assert.Equal(Some 1, run tank.Value simulated plant never)
    Assert.Equal(50, plant.Reads)
    Assert.Equal("heater False", Seq.head plant.Log)
    Assert.Contains("heater True", plant.Log)
    Assert.True(plant.Level > 30L)
    Assert.True plant.Safe

[<Fact>]
let ``reading that takes too long is a fault`` () =
    let plant = Pretend(read = fun count -> if count = 50 then slow 60 else slow 1)
    Assert.Equal(Some 1, run tank.Value simulated plant never)
    Assert.Equal(50, plant.Reads)
    Assert.True plant.Safe

[<Fact>]
let ``a device that ignores being stopped does not keep the outputs from becoming safe`` () =
    use forever = new ManualResetEventSlim()
    let block count = Flow.sync (fun () -> if count = 5 then forever.Wait(TimeSpan.FromSeconds 20.) |> ignore)
    let plant = Pretend(read = block)
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    let began = DateTime.UtcNow
    Assert.Equal(Some 1, run tank.Value clock plant never)
    Assert.True(DateTime.UtcNow - began < TimeSpan.FromSeconds 10.)
    Assert.True plant.Safe
    forever.Set()

[<Fact>]
let ``logic that never ends does not either`` () =
    let endless (text: string) =
        text
            .Replace("    if inputs.stopPressed then", "    if spin inputs.level then")
            .Replace(
                "start : State\n",
                "spin : Int -> Bool\nspin level =\n    if level == 5 then spin level else False\n\nstart : State\n"
            )
    let image = load (build endless)
    let plant = Pretend()
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(Some 1, run image clock plant never)
    Assert.Equal(5L, plant.Level)
    Assert.True plant.Safe

[<Fact>]
let ``logic with a fault makes the outputs safe`` () =
    let fault (text: string) =
        text.Replace("    if inputs.stopPressed then", "    if 9223372036854775807 + inputs.level - 50 < 0 then")
    let plant = Pretend()
    Assert.Equal(Some 1, run (load (build fault)) simulated plant never)
    Assert.True plant.Safe

[<Fact>]
let ``a failing write is a fault, and safe outputs are still tried`` () =
    let plant = Pretend(write = fun count -> if count = 50 then Flow.fail "cable" else Flow.succeed ())
    Assert.Equal(Some 1, run tank.Value simulated plant never)
    Assert.True plant.Safe

[<Fact>]
let ``after a fault the program can start again`` () =
    let restarting (text: string) =
        text.Replace("main =\n", "main =\n    loop |> Task.onError (\\_ -> loop)\n\n\nloop : Task String ()\nloop =\n")
    let plant = Pretend(read = fun count -> if count = 50 || count = 120 then Flow.fail "gone" else Flow.succeed ())
    Assert.Equal(Some 1, run (load (build restarting)) simulated plant never)
    Assert.Equal(120, plant.Reads)
    Assert.True plant.Safe

[<Fact>]
let ``stopping the program makes the outputs safe`` () =
    let plant = Pretend()
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(None, run tank.Value clock plant (fun plant -> plant.Reads > 5))
    Assert.True plant.Safe

let internal goingOn (change: string -> string) = build (_.Replace("retry = 0", "retry = 1000") >> change)

[<Fact>]
let ``reading that leaves no time for the logic is tried again`` () =
    let image = load (goingOn id)
    let told (services: Services) =
        let plant = Pretend(read = fun count -> if count = 10 then slow 50 else slow 1)
        let faults = Faults()
        Assert.Equal(None, run image (services.With<IFaults> faults) plant (fun plant -> plant.Reads > 100))
        Assert.True plant.Safe
        Seq.head faults.Told
    Assert.Contains("Reading the inputs and the logic together took longer than the limit", told simulated)
    // With a seed the time can also be up before the answer is taken.
    for seed in 1L .. 20L do
        let services = noRecordings.With<DotElm.Core.IClock>(SimulatedClock()).With<Seed>(Seed seed)
        Assert.StartsWith("Reading the inputs", told services)

[<Fact>]
let ``after a lost connection it goes on from the state it had, and says so once`` () =
    // The tank is between the marks by then, so only the state says that it was being filled.
    let isGone count = count >= 35 && count < 45
    let plant = Pretend(filled = 40L, read = (fun count -> if isGone count then Flow.fail "gone" else Flow.succeed ()))
    let faults = Faults()
    let recordings = Recordings()
    let services = simulated.With<IRecordings>(recordings).With<IFaults> faults
    Assert.Equal(None, run (load (goingOn id)) services plant (fun plant -> plant.Level >= 80L || plant.Reads > 5000))
    Assert.True(plant.Level >= 80L, $"the level stayed at {plant.Level}")
    Assert.Equal(1, recordings.Saved.Count)
    let told = List.ofSeq faults.Told
    Assert.Equal(2, told.Length)
    Assert.StartsWith("Reading the inputs failed: gone. The outputs are safe.", told[0])
    Assert.EndsWith("Trying again every 1000 milliseconds.", told[0])
    Assert.Equal("Reading and writing work again. The loop goes on.", told[1])
    Assert.True plant.Safe

[<Fact>]
let ``one slow answer does not end a loop that goes on`` () =
    let plant = Pretend(read = fun count -> if count = 20 then slow 60 else slow 1)
    Assert.Equal(None, run (load (goingOn id)) simulated plant (fun plant -> plant.Reads >= 60))
    Assert.True plant.Safe

[<Fact>]
let ``logic with a fault ends the loop also when it goes on after others`` () =
    let fault (text: string) =
        text.Replace("    if inputs.stopPressed then", "    if 9223372036854775807 + inputs.level - 50 < 0 then")
    let plant = Pretend()
    Assert.Equal(Some 1, run (load (goingOn fault)) simulated plant never)
    Assert.True plant.Safe

[<Fact>]
let ``it goes down in steps from the last outputs to the safe ones`` () =
    let steps (text: string) = text.Replace("down = \\_ -> []", "down = \\last -> [ { last | heater = False } ]")
    let log = ConcurrentQueue<string>()
    let read count = if count = 10 then Flow.fail "gone" else Flow.succeed ()
    let plant = Pretend(filled = 40L, read = read, inletSet = (fun on -> log.Enqueue $"inlet {on}"))
    Assert.Equal(Some 1, run (load (build steps)) simulated plant never)
    // The inlet stays as it was while the heater goes off, and closes after that.
    Assert.Equal<string>([ "heater True"; "heater False"; "heater False" ], plant.Log |> Seq.skip (plant.Log.Count - 3))
    Assert.Equal<string>([ "inlet True"; "inlet True"; "inlet False" ], log |> Seq.skip (log.Count - 3))
    Assert.True plant.Safe

[<Fact>]
let ``a try that fails before it wrote anything does not take the steps down again`` () =
    let steps (text: string) = text.Replace("down = \\_ -> []", "down = \\last -> [ { last | heater = False } ]")
    let log = ConcurrentQueue<bool>()
    let read count = if count >= 10 then Flow.fail "gone" else Flow.succeed ()
    let plant = Pretend(filled = 40L, read = read, inletSet = log.Enqueue)
    Assert.Equal(None, run (load (goingOn steps)) simulated plant (fun plant -> plant.Reads >= 13))
    // The inlet was open, stays open for the one step, and never opens again while reading fails.
    let sinceFault = log |> Seq.skip 9 |> List.ofSeq
    Assert.True(sinceFault.Length > 3, $"{sinceFault}")
    Assert.True(sinceFault.Head)
    Assert.DoesNotContain(true, sinceFault.Tail)

[<Fact>]
let ``logic that never ends ends the loop also when it goes on after others`` () =
    let endless (text: string) =
        text
            .Replace("    if inputs.stopPressed then", "    if spin inputs.level then")
            .Replace(
                "start : State\n",
                "spin : Int -> Bool\nspin level =\n    if level == 5 then spin level else False\n\nstart : State\n"
            )
    let plant = Pretend()
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(Some 1, run (load (goingOn endless)) clock plant never)
    Assert.True plant.Safe

[<Fact>]
let ``steps down that fail or never end do not keep the outputs from becoming safe`` () =
    let endless (text: string) =
        text
            .Replace("down = \\_ -> []", "down = spin")
            .Replace(
                "inputs : Int",
                "spin : Tank.Outputs -> List Tank.Outputs\n"
                + "spin last =\n    if last.heater then spin last else spin last\n\n\n"
                + "inputs : Int"
            )
    let read count = if count = 10 then Flow.fail "gone" else Flow.succeed ()
    let plant = Pretend(filled = 40L, read = read)
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(Some 1, run (load (build endless)) clock plant never)
    Assert.True plant.Safe

[<Fact>]
let ``stopping while it waits to try again writes the safe outputs once more`` () =
    // The tenth write is that of the safe outputs, after the tenth reading failed.
    let lost at count = if count = at then Flow.fail "gone" else Flow.succeed ()
    let plant = Pretend(filled = 40L, read = lost 10, write = lost 10)
    let faults = Faults()
    let services = noRecordings.With<IFaults>(faults).With<DotElm.Core.IClock>(SystemClock())
    let image = load (goingOn _.Replace("limit = 50", "limit = 5000"))
    Assert.Equal(None, run image services plant (fun _ -> not faults.Told.IsEmpty))
    Assert.Contains("THE OUTPUTS MAY NOT BE SAFE", Seq.head faults.Told)
    Assert.True plant.Safe

[<Fact>]
let ``the first write may take longer than the limit, and only that one`` () =
    // A write that is on its way gets the limit twice, so this is longer than both.
    let late at = Pretend(write = fun count -> if count = at then slow 160 else Flow.succeed ())
    // The first writes the safe outputs.
    let first = late 2
    Assert.Equal(None, run tank.Value simulated first (fun plant -> plant.Reads >= 20))
    let second = late 3
    Assert.Equal(Some 1, run tank.Value simulated second never)

/// This computer's clock, which somebody sets to another time while the program runs.
type private Adjusted() =
    let real = SystemClock() :> DotElm.Core.IClock
    member val Change = 0. with get, set
    interface DotElm.Core.IClock with
        member _.Zone = real.Zone
        member this.Now = real.Now + this.Change
        member _.Passed = real.Passed
        member _.Until(time, stop) = real.Until(time, stop)

[<Theory>]
[<InlineData(-3_600_000.)>]
[<InlineData(3_600_000.)>]
let ``scans go on in time when somebody sets the computer's clock`` change =
    let clock = Adjusted()
    let plant = Pretend(read = fun count -> Flow.sync (fun () -> if count = 5 then clock.Change <- change))
    let services = noRecordings.With<DotElm.Core.IClock> clock
    let began = Diagnostics.Stopwatch.StartNew()
    let late plant = began.Elapsed > TimeSpan.FromSeconds 10. || (plant: Pretend).Reads >= 15
    Assert.Equal(None, run patientTank.Value services plant late)
    Assert.True(plant.Reads >= 15, $"{plant.Reads} scans in {began.Elapsed}")
    Assert.True plant.Safe

/// The heater goes on with the second write, and the write with this number takes so long to arrive.
let private onItsWay at milliseconds =
    Pretend(filled = 40L, wire = (fun count -> if count = at then milliseconds else 0))

let private safeAfterArrival on (plant: Pretend) =
    plant.Arrival.Wait(TimeSpan.FromSeconds 5.) |> ignore
    let on = List.replicate on "heater True"
    Assert.Equal<string>([ "heater False"; yield! on; "heater False" ], plant.Log)
    Assert.True plant.Safe

[<Fact>]
let ``a write that was on its way when the program was stopped does not undo the safe outputs`` () =
    let plant = onItsWay 2 40
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(None, run patientTank.Value clock plant (fun plant -> plant.Writes = 2))
    safeAfterArrival 1 plant

[<Fact>]
let ``a write that arrives after the limit does not either`` () =
    let plant = onItsWay 3 75
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(Some 1, run tank.Value clock plant never)
    safeAfterArrival 2 plant

[<Fact>]
let ``stopping while the inputs are read makes the outputs safe, also when a write takes time`` () =
    let read count = if count = 3 then slow 45 else Flow.succeed ()
    let plant = Pretend(filled = 40L, read = read, write = (fun _ -> slow 5))
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(None, run patientTank.Value clock plant (fun plant -> plant.Reads = 3))
    Assert.Equal<string>([ "heater False"; "heater True"; "heater False" ], plant.Log)
    Assert.True plant.Safe

let internal fromZero () = silent.With<DotElm.Core.IClock>(SimulatedClock())
let internal lines (text: string) = text.TrimEnd('\n').Split '\n' |> List.ofArray

[<Fact>]
let ``after a fault the last scans are saved, once the outputs are safe`` () =
    let plant = Pretend(read = fun count -> if count = 50 then Flow.fail "no answer" else Flow.succeed ())
    let safe = ref false
    let recordings = Recordings()
    let watching =
        { new IRecordings with
            member _.Save(name, text) =
                safe.Value <- plant.Safe
                (recordings :> IRecordings).Save(name, text)
        }
    Assert.Equal(Some 1, run tank.Value (fromZero().With<IRecordings> watching) plant never)
    Assert.True safe.Value
    match lines (Assert.Single recordings.Saved) with
    | first :: scans ->
        Assert.Contains("Reading the inputs failed: no answer", first)
        Assert.True(first.Contains "\"start\":\"{ filling = False, heating = False }\"", first)
        // The first reading only readies everything, and the last one failed.
        Assert.Equal(48, scans.Length)
        Assert.StartsWith("{\"time\":\"1970-01-01T00:00:00Z\",\"inputs\":\"{ level = ", scans.Head)
        Assert.Contains("\"outputs\":\"{ heater = ", scans.Head)
    | [] -> failwith "nothing was saved"

[<Fact>]
let ``a scan whose logic failed is saved with its inputs`` () =
    let fault (text: string) =
        text.Replace(
            "    if inputs.stopPressed then",
            "    if inputs.level > 50 && 9223372036854775807 + inputs.level < 0 then"
        )
    let recordings = Recordings()
    let plant = Pretend(filled = 45L)
    Assert.Equal(Some 1, run (load (build fault)) (fromZero().With<IRecordings> recordings) plant never)
    let last = lines (Assert.Single recordings.Saved) |> List.last
    Assert.Contains("level = 51", last)
    Assert.DoesNotContain("outputs", last)

[<Fact>]
let ``a recording that cannot be saved changes nothing else`` () =
    let plant = Pretend(read = fun count -> if count = 50 then Flow.fail "no answer" else Flow.succeed ())
    let services = fromZero().With<IRecordings>(Recordings(fail = "the disk is full"))
    Assert.Equal(Some 1, run tank.Value services plant never)
    Assert.True plant.Safe

[<Fact>]
let ``with keep = 0, or when it is stopped, a program saves nothing`` () =
    let recordings = Recordings()
    let services = fromZero().With<IRecordings> recordings
    let image = load (build _.Replace("keep = 10 * 60 * 1000", "keep = 0"))
    let plant = Pretend(read = fun count -> if count = 50 then Flow.fail "no answer" else Flow.succeed ())
    Assert.Equal(Some 1, run image services plant never)
    let real = services.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(None, run tank.Value real (Pretend()) (fun plant -> plant.Reads > 5))
    Assert.Empty recordings.Saved

/// One loop runs twice, side by side. The second begins half a scan later, and is also the second to fail, because the
/// program ends with it.
[<Fact>]
let ``a loop that is run again begins with its own start, not with what the run before it remembered`` () =
    let image = load (build id)
    for _ in 1..2 do
        let plant = Pretend(read = fun count -> if count = 50 then Flow.fail "no answer" else Flow.succeed ())
        let recordings = Recordings()
        Assert.Equal(Some 1, run image (fromZero().With<IRecordings> recordings) plant never)
        let first = List.head (lines (Assert.Single recordings.Saved))
        Assert.True(first.Contains "\"start\":\"{ filling = False, heating = False }\"", first)

[<Fact>]
let ``each run of a loop has a recording of its own`` () =
    let twice (text: string) =
        text
            .Replace("import Tank\n", "import Process\nimport Tank\n")
            .Replace(
                "main =\n",
                "main =\n    Process.spawn loop\n        |> Task.andThen (\\_ -> Process.sleep 50)\n"
                + "        |> Task.andThen (\\_ -> loop)\n\n\nloop : Task String ()\nloop =\n"
            )
    let recordings = Recordings()
    let plant = Pretend(read = fun count -> if count >= 41 then Flow.fail "gone" else Flow.succeed ())
    Assert.Equal(Some 1, run (load (build twice)) (fromZero().With<IRecordings> recordings) plant never)
    Assert.Equal(2, recordings.Saved.Count)
    for text in recordings.Saved do
        let times = [
            for line in (lines text).Tail do
                (Json.JsonDocument.Parse line).RootElement.GetProperty("time").GetDateTime()
        ]
        Assert.True(times.Length > 10)
        for earlier, later in List.pairwise times do
            Assert.Equal(100., (later - earlier).TotalMilliseconds)

[<Fact>]
let ``a folder holds the last ten recordings, and touches nothing else`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-recordings-"
    try
        File.WriteAllText(Path.Combine(folder.FullName, "0-mine.txt"), "mine")
        let recordings = FolderOfRecordings folder.FullName :> IRecordings
        for number in 10..25 do
            match recordings.Save($"{number}", $"text {number}").RunSynchronously((), CancellationToken.None) with
            | Exit.Success path -> Assert.Equal($"text {number}", File.ReadAllText path)
            | Exit.Failure cause -> failwith (string cause)
        let names = [ for path in Directory.GetFiles folder.FullName -> Path.GetFileName path ] |> List.sort
        Assert.Equal<string list>("0-mine.txt" :: [ for number in 16..25 -> $"{number}.recording.jsonl" ], names)
    finally
        folder.Delete true

let private recipeTank =
    """module Tank exposing (Inputs, Outputs, Recipe, Settings, State, fromBounds, safe, scan, start)


type Settings =
    invariant (Settings bounds) -> bounds.low < bounds.high
    | Settings
        { low : Int
        , high : Int
        }


fromBounds : Int -> Int -> Settings
fromBounds lowest highest =
    if lowest < highest then
        Settings { low = lowest, high = highest }

    else
        Settings { low = 0, high = 1 }


low : Settings -> Int
low (Settings bounds) =
    bounds.low


high : Settings -> Int
high (Settings bounds) =
    bounds.high


type alias Recipe =
    { target : Int }


type alias Inputs =
    { temperature : Int
    , recipe : Recipe
    , settings : Settings
    , start : Bool
    }


type alias Outputs =
    { heater : Bool }


type State
    = Idle
    | Filling Recipe
    | Heating Recipe


recipeStays : State -> State -> Bool
recipeStays before after =
    case ( before, after ) of
        ( Filling first, Filling second ) ->
            first == second

        ( Filling first, Heating second ) ->
            first == second

        ( Heating first, Filling second ) ->
            first == second

        ( Heating first, Heating second ) ->
            first == second

        _ ->
            True


start : State
start =
    Idle


safe : Outputs
safe =
    { heater = False }


scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ensures recipeStays state (Tuple.first result)
    ensures
        not (Tuple.second result).heater
            || (low inputs.settings <= inputs.temperature && inputs.temperature < high inputs.settings)
    let
        limit =
            high inputs.settings

        canHeat recipe =
            low inputs.settings <= inputs.temperature
                && inputs.temperature < recipe.target
                && inputs.temperature < limit
    in
    case state of
        Idle ->
            if inputs.start then
                ( Filling inputs.recipe, safe )

            else
                ( Idle, safe )

        Filling recipe ->
            ( Heating recipe, { heater = canHeat recipe } )

        Heating recipe ->
            if inputs.temperature >= recipe.target then
                ( Idle, safe )

            else if inputs.temperature >= limit then
                ( Heating recipe, safe )

            else
                ( Heating recipe, { heater = canHeat recipe } )
"""

let private recipeMain =
    """module Main exposing (main)

import Control
import Plant
import Settings
import Tank
import Task exposing (Task)


main : Task String ()
main =
    Control.run
        { every = 100
        , limit = 50
        , keep = 10 * 60 * 1000
        , read = read
        , scan = Tank.scan
        , write = write
        , safe = Tank.safe
        , down = \_ -> []
        , retry = 0
        , start = Tank.start
        }


read : Task String Tank.Inputs
read =
    Task.map3
        (\temperature recipe settings ->
            { temperature = temperature
            , recipe = { target = recipe }
            , settings = settings
            , start = True
            }
        )
        Plant.temperature
        Settings.recipe
        (Settings.limits Tank.fromBounds)


write : Tank.Outputs -> Task String ()
write outputs =
    Plant.setHeater outputs.heater
"""

let private recipeImage = lazy (load (buildSources recipeMain recipeTank))

let internal capture arguments =
    let previousOutput, previousError = Console.Out, Console.Error
    use output = new StringWriter()
    use error = new StringWriter()
    try
        Console.SetOut output
        Console.SetError error
        let code = DotElm.Cli.Program.main (Array.ofList arguments)
        code, output.ToString(), error.ToString()
    finally
        Console.SetOut previousOutput
        Console.SetError previousError

let private settingsAt count =
    if count <= 3 then 10L, 60L
    elif count = 4 then 60L, 50L
    elif count = 5 then 10L, 11L
    else 10L, 60L

let private temperatureAt count =
    match count with
    | 1
    | 2
    | 3 -> 10L
    | 4 -> 11L
    | 5
    | 6 -> 12L
    | 7 -> 30L
    | _ -> 15L

let private recipeAt count = if count < 4 then 30L else 12L

[<Fact>]
let ``a recipe change waits for the next batch and a safety limit applies in the next scan`` () =
    let plant = Pretend(temperatureAt = temperatureAt, recipeAt = recipeAt, settingsAt = settingsAt)
    let previous = Console.Out
    use output = new StringWriter()
    try
        Console.SetOut output
        let clock = noRecordings.With<DotElm.Core.IClock>(SimulatedClock())
        Assert.Equal(None, run recipeImage.Value clock plant (fun plant -> plant.Writes >= 9))
    finally
        Console.SetOut previous
    Assert.Equal<string list>(
        [
            "heater False"
            "heater False"
            "heater True"
            "heater True"
            "heater False"
            "heater True"
            "heater False"
            "heater False"
            "heater False"
        ],
        [ for line in plant.Log |> Seq.truncate 9 -> line ]
    )
    Assert.Contains("settings refused: low 60 must be below high 50", output.ToString())

[<Fact>]
let ``the settings invariant is proved for the logic rules`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm-settings-")
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder.FullName, "elm.json"), "{}")
        File.WriteAllText(Path.Combine(folder.FullName, "src/Tank.elm"), recipeTank)
        let code, output, errors = capture [ "prove"; "--project"; folder.FullName; "--format"; "json" ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Contains("fromBounds/Settings.invariant1", output)
        Assert.Contains("scan/ensures1", output)
        Assert.Contains("\"code\":\"Q001\"", output)
    finally
        folder.Delete true

[<Fact>]
let ``a recording with a changed recipe and limit replays, and changed logic names the scan`` () =
    let recordings = Recordings()
    let plant =
        Pretend(
            temperatureAt = temperatureAt,
            recipeAt = recipeAt,
            settingsAt = settingsAt,
            write = (fun count -> if count = 10 then Flow.fail "cable" else Flow.succeed ())
        )
    Assert.Equal(Some 1, run recipeImage.Value (fromZero().With<IRecordings> recordings) plant never)
    let saved = Assert.Single recordings.Saved
    let folder = Directory.CreateTempSubdirectory("dotelm-settings-replay-")
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder.FullName, "elm.json"), "{}")
        let tankFile = Path.Combine(folder.FullName, "src/Tank.elm")
        let recordingFile = Path.Combine(folder.FullName, "test.recording.jsonl")
        File.WriteAllText(recordingFile, saved)
        File.WriteAllText(tankFile, recipeTank)
        let code, output, errors =
            capture [ "replay"; recordingFile; "--project"; folder.FullName; "--logic"; "Tank.scan" ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Contains("The logic decides the same in all", output)
        File.WriteAllText(
            tankFile,
            recipeTank.Replace("inputs.temperature >= recipe.target", "inputs.temperature > recipe.target")
        )
        let code, output, errors =
            capture [ "replay"; recordingFile; "--project"; folder.FullName; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Scan 7 at ", output)
        Assert.Contains("then: { heater = False }", output)
        Assert.Contains("now: { heater = True }", output)
    finally
        folder.Delete true
