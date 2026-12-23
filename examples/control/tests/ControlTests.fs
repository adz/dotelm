/// The tank's program against a pretend plant: whatever goes wrong, the outputs end up safe.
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
open DotElm.Compiler
open DotElm.Compiler.Checking
open Xunit

let private root =
    let rec up folder =
        if File.Exists(Path.Combine(folder, "DotElm.slnx")) then folder else up (Path.GetDirectoryName folder)
    up AppContext.BaseDirectory

let private folder name = Path.Combine(root, "builtin", name)

let private build (change: string -> string) =
    let catalog =
        DotElm.Cli.Catalogs.loadWith root [ folder "control"; folder "new/control/plant" ]
        |> DotElm.Cli.Host.run
        |> Result.defaultWith (Diagnostics.text >> failwith)
    let source name : SourceFile = {
        Id = { Package = "app"; Name = [ name ] }
        Path = $"src/{name}.elm"
        Text = change (File.ReadAllText(Path.Combine(folder "new/control", "src", name + ".elm")))
    }
    Build.program
        "Tank"
        catalog
        [ typeof<Order>.Assembly; typeof<Loop>.Assembly; typeof<Plant>.Assembly ]
        [ source "Main"; source "Tank" ]
        (Build.Purpose.Run "Main.main")
    |> Result.defaultWith failwith

let private load (bytes: byte array) = Host.Load(new MemoryStream(bytes))
let private tank = lazy (load (build id))
/// A slow computer does not end this one with a fault.
let private patientTank = lazy (load (build _.Replace("limit = 50", "limit = 5000")))

/// Fills by one and warms by one with every scan, so that after 50 scans both outputs are on.
/// `wire` is how many milliseconds a write of the heater is on its way. Nothing can call it back.
type private Pretend
    (
        ?read: int -> Flow<World, string, unit>,
        ?write: int -> Flow<World, string, unit>,
        ?wire: int -> int,
        ?filled: int64
    ) =
    let mutable reads, writes, temperature, heater, inlet = 0, 0, 10L, true, true
    let mutable level = defaultArg filled 0L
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
        member _.Temperature = flow {
            temperature <- temperature + (if heater then 1L else 0L)
            return temperature
        }
        member this.SetHeater on = flow {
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
        member _.SetInlet on = flow { inlet <- on }

/// What programs save, in the order in which they do.
type private Recordings(?fail: string) =
    member val Saved = ConcurrentQueue<string>()
    interface IRecordings with
        member this.Save(name, text) = flow {
            match fail with
            | Some reason -> return! Flow.fail reason
            | None ->
                this.Saved.Enqueue text
                return name
        }
let private noRecordings = Services.None.With<IRecordings>(Recordings())
let private simulated = noRecordings.With<DotElm.Core.IClock>(SimulatedClock())

let private run (image: ElmImage) (services: Services) (plant: Pretend) stopAfter =
    use stop = new CancellationTokenSource()
    let services = services.With<IPlant> plant
    use watcher =
        new Timer((fun _ -> if stopAfter plant then stop.Cancel()), null, TimeSpan.Zero, TimeSpan.FromMilliseconds 1.)
    use errors = new StringWriter()
    try
        let work = Host.Run(image, services, stop.Token)
        Some(work.WaitAsync(TimeSpan.FromSeconds 30.).GetAwaiter().GetResult())
    with :? OperationCanceledException ->
        None

let private never (_: Pretend) = false
let private slow milliseconds : Flow<World, string, unit> =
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

/// The second write turns the heater on, and takes this long to arrive.
let private onItsWay milliseconds = Pretend(filled = 40L, wire = (fun count -> if count = 2 then milliseconds else 0))

let private safeAfterArrival (plant: Pretend) =
    plant.Arrival.Wait(TimeSpan.FromSeconds 5.) |> ignore
    Assert.Equal<string>([ "heater False"; "heater True"; "heater False" ], plant.Log)
    Assert.True plant.Safe

[<Fact>]
let ``a write that was on its way when the program was stopped does not undo the safe outputs`` () =
    let plant = onItsWay 40
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(None, run patientTank.Value clock plant (fun plant -> plant.Writes = 2))
    safeAfterArrival plant

[<Fact>]
let ``a write that arrives after the limit does not either`` () =
    let plant = onItsWay 75
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(Some 1, run tank.Value clock plant never)
    safeAfterArrival plant

[<Fact>]
let ``stopping while the inputs are read makes the outputs safe, also when a write takes time`` () =
    let read count = if count = 3 then slow 45 else Flow.succeed ()
    let plant = Pretend(filled = 40L, read = read, write = (fun _ -> slow 5))
    let clock = noRecordings.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(None, run patientTank.Value clock plant (fun plant -> plant.Reads = 3))
    Assert.Equal<string>([ "heater False"; "heater True"; "heater False" ], plant.Log)
    Assert.True plant.Safe

let private fromZero () = Services.None.With<DotElm.Core.IClock>(SimulatedClock())
let private lines (text: string) = text.TrimEnd('\n').Split '\n' |> List.ofArray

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
        Assert.Contains("\"start\":\"{ filling = False, heating = False }\"", first)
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
