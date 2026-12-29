/// The Modbus library and a control program that uses it, against a pretend device on a real connection.
module Example.Modbus.Tests

open System
open System.Diagnostics
open System.IO
open System.Net
open System.Net.Sockets
open System.Threading
open System.Threading.Tasks
open DotElm
open DotElm.Core
open DotElm.Tests
open DotElm.Tests.Libraries
open DotElm.Connection
open Example.Modbus.Device
open Xunit

let private build (sources: (string * string) list) =
    loadedWith own [ for name, text in sources -> source name text ] "Main.main"

let private device () =
    let tank = new Tank(0)
    tank.Start()
    tank

let private services () =
    let kept = new KeptConnections(Axial.Network.Network.live)
    kept,
    Services.None
        .With<IClock>(SystemClock())
        .With<IKept>(kept)
        .With<DotElm.Control.IFaults>(DotElm.Control.FaultsOnConsole())
        .With<DotElm.Control.IRecordings>(
            DotElm.Control.FolderOfRecordings(Path.Combine(Path.GetTempPath(), "dotelm-modbus-tests"))
        )

/// Runs a task written in Elm. It fails with what it found when that is not what was expected.
let private runTask patience port (work: string) =
    let image =
        build [
            "Main",
            $"""module Main exposing (main)
import Modbus
import Process
import Task exposing (Task)
plc = Modbus.device "127.0.0.1" {port} 1 |> Modbus.waiting {patience}
expect wanted found = if wanted == found then Task.succeed () else Task.fail (Debug.toString found)
fails wanted task =
    Task.andThen (\_ -> Task.fail "it did not fail") task
        |> Task.onError (\problem -> if String.contains wanted problem then Task.succeed () else Task.fail problem)
main : Task String ()
main =
{work}
"""
        ]
    let kept, services = services ()
    use _ = kept
    use errors = new StringWriter()
    let before = Console.Error
    Console.SetError errors
    try
        let code = Host.Run(image, services).WaitAsync(TimeSpan.FromSeconds 30.).GetAwaiter().GetResult()
        Assert.True((code = 0), errors.ToString())
    finally
        Console.SetError before

let private until what (condition: unit -> bool) =
    let watch = Stopwatch.StartNew()
    while not (condition ()) do
        if watch.Elapsed > TimeSpan.FromSeconds 20. then failwith $"This did not happen: {what}"
        Thread.Sleep 2

[<Fact>]
let ``what is written can be read again`` () =
    use tank = device ()
    runTask
        5000
        tank.Port
        """    Modbus.writeRegisters plc 10 [ 0, 1, 65535, -2 ]
        |> Task.andThen (\_ -> Modbus.readRegisters plc 9 6)
        |> Task.andThen (expect [ 0, 0, 1, 65535, 65534, 0 ])
        |> Task.andThen (\_ -> Modbus.readInputRegisters plc 13 1)
        |> Task.andThen (List.map Modbus.signed >> expect [ -2 ])
        |> Task.andThen (\_ -> Modbus.writeCoils plc 3 (List.repeat 8 True ++ [ False, True ]))
        |> Task.andThen (\_ -> Modbus.readCoils plc 2 12)
        |> Task.andThen (expect (False :: List.repeat 8 True ++ [ False, True, False ]))
        |> Task.andThen (\_ -> Modbus.readInputs plc 0 2)
        |> Task.andThen (expect [ False, False ])
        |> Task.andThen (\_ -> Modbus.writeCoils plc 0 (List.repeat 1968 True))
        |> Task.andThen (\_ -> Modbus.readCoils plc 0 2000)
        |> Task.andThen (List.filter identity >> List.length >> expect 1968)
        |> Task.andThen (\_ -> Modbus.readRegisters plc 0 125)
        |> Task.andThen (List.length >> expect 125)"""

[<Fact>]
let ``names stand for addresses, and neighbours travel in one request`` () =
    use tank = device ()
    let mutable asked = 0
    tank.Delay <-
        fun () ->
            asked <- asked + 1
            Task.CompletedTask
    runTask
        5000
        tank.Port
        """    let
        coils = [ Modbus.coil "inlet" 1 |> Modbus.set True, Modbus.coil "heater" 0 |> Modbus.set False ]
        registers = [ Modbus.register "speed" 1 |> Modbus.set -2, Modbus.register "level" 0 |> Modbus.set 40 ]
    in
    Modbus.write plc coils
        |> Task.andThen (\_ -> Modbus.write plc registers)
        |> Task.andThen (\_ -> Modbus.write plc [])"""
    Assert.Equal((false, true, 2), (tank.Heater, tank.Inlet, asked))
    asked <- 0
    runTask
        5000
        tank.Port
        """    Modbus.map5 (\a b c d e -> ( [ a, b, c ], d, e ))
        (Modbus.inputRegister "speed" 1 |> Modbus.map Modbus.signed)
        (Modbus.inputRegister "level" 0)
        (Modbus.register "level" 0 |> Modbus.asInput)
        (Modbus.coil "inlet" 1 |> Modbus.asInput)
        (Modbus.map2 Tuple.pair (Modbus.input "stop" 0) (Modbus.inputRegister "the level again" 0))
        |> Modbus.read plc
        |> Task.andThen (expect ( [ -2, 40, 40 ], True, ( False, 40 ) ))"""
    // Input registers, a holding register, a coil and an input.
    Assert.Equal(4, asked)

[<Fact>]
let ``what is wrong with a name is said with the name, before anything is written`` () =
    use tank = device ()
    let mutable asked = 0
    tank.Delay <-
        fun () ->
            asked <- asked + 1
            Task.CompletedTask
    runTask
        5000
        tank.Port
        """    let
        a = Modbus.coil "a" 0 |> Modbus.set True
        alsoA = Modbus.coil "b" 0 |> Modbus.set False
        b = Modbus.coil "b" 2 |> Modbus.set True
        speed = Modbus.register "speed" 0 |> Modbus.set 65536
        apart = "a (coil 0) and b (coil 2) do not fit into one request"
    in
    fails "a (coil 0) and b (coil 0) are the same address" (Modbus.write plc [ a, alsoA ])
        |> Task.andThen (\_ -> fails apart (Modbus.write plc [ b, a ]))
        |> Task.andThen (\_ -> fails "speed (register 0): Modbus writing 1 to 0" (Modbus.write plc [ speed ]))"""
    Assert.Equal((0, false), (asked, tank.Heater))
    runTask
        5000
        tank.Port
        """    let
        settings =
            [ Modbus.register "speed" 0 |> Modbus.set 9
            , Modbus.coil "b" 2 |> Modbus.set True
            , Modbus.coil "a" 0 |> Modbus.set True
            ]
        far = Modbus.inputRegister "far" 1000
        held name at = Modbus.register name at |> Modbus.asInput
        four = Modbus.map4 (\a b c d -> a + b + c + d) (held "a" 10) (held "b" 11) (held "c" 12) (held "d" 13)
        nobody = Modbus.device "127.0.0.1" 1502 256
        allNames = "a (register 10), b (register 11), c (register 12) and 1 more: Modbus"
    in
    Modbus.writeInParts plc settings
        |> Task.andThen (\_ -> fails "far (input register 1000): Modbus reading 1 from 1000" (Modbus.read plc far))
        |> Task.andThen (\_ -> fails allNames (Modbus.read nobody four))"""
    Assert.Equal((4, true, true, 9), (asked, tank.Heater, tank.Coil 2, tank.Register 0))

[<Fact>]
let ``what cannot be asked or is refused fails with the reason`` () =
    use tank = device ()
    runTask
        5000
        tank.Port
        """    fails "it has no such address" (Modbus.readRegisters plc 999 2)
        |> Task.andThen (\_ -> fails "1 to 125 values" (Modbus.readRegisters plc 0 126))
        |> Task.andThen (\_ -> fails "1 to 2000 values" (Modbus.readCoils plc 0 0))
        |> Task.andThen (\_ -> fails "1 to 123 values" (Modbus.writeRegisters plc 0 []))
        |> Task.andThen (\_ -> fails "addresses are 0 to 65535" (Modbus.readCoils plc 65535 2))
        |> Task.andThen (\_ -> fails "addresses are 0 to 65535" (Modbus.readCoils plc -1 1))
        |> Task.andThen (\_ -> fails "not 65536" (Modbus.writeRegisters plc 0 [ 1, 65536 ]))
        |> Task.andThen (\_ -> fails "there is no unit 256" (Modbus.readCoils (Modbus.device "127.0.0.1" 1502 256) 0 1))
        |> Task.andThen (\_ -> Modbus.readRegisters plc 0 2)
        |> Task.andThen (expect [ 0, 0 ])"""

[<Fact>]
let ``a device that is not there, is silent or answers nonsense is a failure, and the next call works`` () =
    use nobody = new TcpListener(IPAddress.Loopback, 0)
    nobody.Start()
    let free = (nobody.LocalEndpoint :?> IPEndPoint).Port
    nobody.Stop()
    runTask 5000 free """    fails "nothing accepts a connection there" (Modbus.readRegisters plc 0 1)"""
    use tank = device ()
    tank.Register 0 <- 7
    let mutable asked = 0
    // The first request is never answered. A request on the same connection would wait behind it.
    let never = TaskCompletionSource()
    let delay () : Task =
        asked <- asked + 1
        if asked = 1 then never.Task else Task.CompletedTask
    tank.Delay <- delay
    runTask
        500
        tank.Port
        """    fails "no answer within 0.5 seconds" (Modbus.readInputRegisters plc 0 1)
        |> Task.andThen (\_ -> Modbus.readInputRegisters plc 0 1)
        |> Task.andThen (expect [ 7 ])"""
    asked <- 1
    // The answer to another request, and one that is too short.
    let change (answer: byte array) =
        match asked with
        | 2 -> [| 1uy; 1uy; 0uy |]
        | 3 -> [| 4uy; 0uy; 0uy |]
        | _ -> answer
    tank.Change <- change
    runTask
        5000
        tank.Port
        """    fails "in `function`: 1 can't be there" (Modbus.readInputRegisters plc 0 1)
        |> Task.andThen (\_ -> fails "in `bytes`: 0 can't be there" (Modbus.readInputRegisters plc 0 1))
        |> Task.andThen (\_ -> Modbus.readInputRegisters plc 0 1)
        |> Task.andThen (expect [ 7 ])"""

[<Fact>]
let ``a connection that the device closed while nothing was asked is made again`` () =
    use tank = device ()
    let mutable timer: Timer = null
    let dropSoon answer =
        if isNull timer then timer <- new Timer((fun _ -> tank.Drop()), null, 50, Timeout.Infinite)
        answer
    tank.Change <- dropSoon
    runTask
        5000
        tank.Port
        """    Modbus.readRegisters plc 0 1
        |> Task.andThen (\_ -> Process.sleep 400)
        |> Task.andThen (\_ -> Modbus.readRegisters plc 0 1)
        |> Task.andThen (expect [ 0 ])"""

let private folder = Path.Combine(root, "examples", "modbus", "src")

[<Fact>]
let ``the tank is controlled, made safe at the end, and controlled again after a broken connection`` () =
    use tank = device ()
    let source name = name, File.ReadAllText(Path.Combine(folder, name + ".elm"))
    let main = (snd (source "Main")).Replace("limit = 50", "limit = 1000")
    let image = build [ "Main", main.Replace("every = 100", "every = 5"); source "Plc"; source "Tank" ]
    let kept, services = services ()
    use _ = kept
    use stop = new CancellationTokenSource()
    let given =
        { new DotElm.Start.ISettings with
            member _.Given() = {
                File = "settings.json"
                Text = Some(File.ReadAllText(Path.Combine(root, "examples", "modbus", "settings.json")))
                Variables = [ "TCP_PORT", string tank.Port ]
            }
        }
    let services = services.With<DotElm.Start.ISettings> given
    let running = Host.Run(image, services, stop.Token)
    until "the inlet opens" (fun () -> tank.Inlet && not tank.Heater)
    tank.Register 0 <- 40
    until "the heater goes on" (fun () -> tank.Heater)
    tank.Press true
    until "the stop button switches everything off" (fun () -> not tank.Heater && not tank.Inlet)
    tank.Press false
    until "it goes on again" (fun () -> tank.Heater)
    tank.Drop()
    tank.Register 0 <- 90
    until "it is controlled again" (fun () -> not tank.Inlet && tank.Heater)
    stop.Cancel()
    try
        running.WaitAsync(TimeSpan.FromSeconds 20.).GetAwaiter().GetResult() |> ignore
    with :? OperationCanceledException ->
        ()
    Assert.False(tank.Heater || tank.Inlet)

let private onSimulatedLine =
    lazy
        (let source name = name, File.ReadAllText(Path.Combine(folder, name + ".elm"))
         build [ source "Main"; source "Plc"; source "Tank" ])

/// The program of the example for 120 simulated seconds. The line fails at any moment in the first 60.
let private controlled (seed: int64) =
    let clock = SimulatedClock()
    let seconds () = (clock :> IClock).Passed / 1000.
    let power = Power(Seed(-seed))
    let network = SimulatedNetwork power
    use tank = new Tank(0)
    use stop = new CancellationTokenSource()
    let mutable steps, asked, wrong = 0, [], []
    let answer (request: byte array) =
        while steps < int (seconds ()) do
            tank.Step()
            steps <- steps + 1
        network.Unreliable <- seconds () < 60.
        asked <- seconds () :: asked
        if seconds () > 120. then stop.Cancel()
        let reply = tank.Reply request
        // What it was just told to do has to be right for the water that is there. It moves one step at most between
        // reading and writing.
        if request[7] = 15uy && tank.Heater && (tank.Register 0 < 29 || tank.Register 1 > 61) then
            wrong <- $"heats at level {tank.Register 0} and {tank.Register 1} degrees" :: wrong
        reply
    network.Add("127.0.0.1", 1502, answer)
    let settings =
        { new DotElm.Start.ISettings with
            member _.Given() = {
                File = "settings.json"
                Text = Some(File.ReadAllText(Path.Combine(root, "examples", "modbus", "settings.json")))
                Variables = []
            }
        }
    let nowhere =
        { new DotElm.Control.IRecordings with
            member _.Save(name, _) = Axial.Flow.succeed name
        }
    let quiet =
        { new DotElm.Control.IFaults with
            member _.Tell _ = Axial.Flow.succeed ()
        }
    let services =
        Services.None
            .With<IClock>(clock)
            .With<Seed>(Seed seed)
            .With<IKept>(new KeptConnections(network))
            .With<DotElm.Control.IFaults>(quiet)
            .With<DotElm.Control.IRecordings>(nowhere)
            .With<DotElm.Start.ISettings>(settings)
    try
        Host.Run(onSimulatedLine.Value, services, stop.Token).GetAwaiter().GetResult() |> ignore
    with :? OperationCanceledException ->
        ()
    {|
        Asked = List.rev asked
        Wrong = wrong
        IsOff = not (tank.Heater || tank.Inlet)
        Level = tank.Register 0
        Story = String.concat "\n" power.Story
    |}

[<Fact>]
let ``the tank is controlled again after every failure of the line, and is never heated without water`` () =
    for seed in 1L .. 15L do
        let run = controlled seed
        let what = $"seed {seed}, level {run.Level}, {run.Wrong}\n{run.Story}"
        Assert.True(List.isEmpty run.Wrong, what)
        Assert.True((run.Level >= 55 && run.Level <= 85), what)
        Assert.True(run.IsOff, "It is not off at the end: " + what)
        // The last late answer comes 20 seconds after the line is good again. From then on every scan asks.
        let after = run.Asked |> List.filter (fun time -> time > 85.) |> List.pairwise
        Assert.True(List.length after > 200, what)
        Assert.All(after, (fun (one, next) -> Assert.True(next - one < 0.3, what)))
