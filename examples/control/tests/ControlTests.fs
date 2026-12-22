/// The tank's program against a pretend plant: whatever goes wrong, the outputs end up safe.
module Example.Control.Tests.ControlTests

open System
open System.Collections.Concurrent
open System.IO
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

let private folder name = Path.Combine(root, "platform", name)

let private build (change: string -> string) =
    let catalog =
        Bootstrap.load root
        |> Result.bind (Bootstrap.add (folder "control"))
        |> Result.bind (Bootstrap.add (folder "new/control/plant"))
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

/// Fills by one and warms by one with every scan, so that after 50 scans both outputs are on.
type private Pretend(?read: int -> Flow<World, string, unit>, ?write: int -> Flow<World, string, unit>) =
    let mutable reads, writes, level, temperature, heater, inlet = 0, 0, 0L, 10L, true, true
    let doing (work: (int -> Flow<World, string, unit>) option) count =
        match work with
        | Some work -> work count
        | None -> Flow.succeed ()
    member val Log = ConcurrentQueue<string>()
    member _.Safe = not heater && not inlet
    member _.Reads = reads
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
            heater <- on
            this.Log.Enqueue $"heater {on}"
        }
        member _.SetInlet on = flow { inlet <- on }

let private simulated = Services.None.With<DotElm.Core.IClock>(SimulatedClock())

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
    let clock = Services.None.With<DotElm.Core.IClock>(SystemClock())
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
    let clock = Services.None.With<DotElm.Core.IClock>(SystemClock())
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
    let clock = Services.None.With<DotElm.Core.IClock>(SystemClock())
    Assert.Equal(None, run tank.Value clock plant (fun plant -> plant.Reads > 5))
    Assert.True plant.Safe
