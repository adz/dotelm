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
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Connection
open Example.Modbus.Device
open Xunit

let private root =
    let rec up folder =
        if File.Exists(Path.Combine(folder, "DotElm.slnx")) then folder else up (Path.GetDirectoryName folder)
    up AppContext.BaseDirectory

let private build (sources: (string * string) list) =
    let catalog =
        [ "connection"; "control"; "messages"; "modbus"; "settings" ]
        |> List.map (fun name -> Path.Combine(root, "packages", name))
        |> DotElm.Cli.Catalogs.loadWith root
        |> DotElm.Cli.Host.run
        |> Result.defaultWith (Diagnostics.text >> failwith)
    let sources: SourceFile list = [
        for name, text in sources ->
            { Id = { Package = "app"; Name = [ name ] }; Path = $"src/{name}.elm"; Text = text }
    ]
    Build.program
        "Modbus"
        catalog
        [
            typeof<Order>.Assembly
            typeof<DotElm.Control.Loop>.Assembly
            typeof<IKept>.Assembly
            typeof<DotElm.Start.ISettings>.Assembly
        ]
        sources
        (Build.Purpose.Run "Main.main")
    |> Result.defaultWith failwith
    |> fun bytes -> Host.Load(new MemoryStream(bytes))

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
    let image = build [ "Main", main.Replace("every = 100", "every = 5"); source "Tank" ]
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
