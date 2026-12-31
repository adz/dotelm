/// Speed checks that use counts and ratios, not a particular computer's clock speed.
module DotElm.Speed.Steady

open System
open System.Diagnostics
open System.IO
open System.Net
open System.Net.Http
open System.Net.Sockets
open System.Reflection
open System.Threading
open System.Threading.Tasks
open DotElm.Cli
open DotElm.Cli.Sources

let private waiting = 2000
let private quickCount = 2000
let private pause (seconds: float) = TimeSpan.FromSeconds seconds
let private wait (work: Task<'value>) = work.GetAwaiter().GetResult()

// Only /wait sleeps. Count timers once they have been armed, without adding a continuation for each one.
let private clock (arrived: CountdownEvent) =
    let real = DotElm.Core.SystemClock() :> DotElm.Core.IClock
    { new DotElm.Core.IClock with
        member _.Now = real.Now
        member _.Passed = real.Passed
        member _.Zone = real.Zone
        member _.Until(time, stop) =
            let timer = real.Until(time, stop)
            arrived.Signal() |> ignore
            timer
    }

let serve file =
    use arrived = new CountdownEvent(waiting)
    use image = File.OpenRead file
    use stop = new CancellationTokenSource()
    let services =
        DotElm.Services.None.With<DotElm.Core.IClock>(clock arrived)
        |> DotElm.Web.Raw.Services
        |> DotElm.Terminal.ThisTerminal.Add
    let running = DotElm.Host.Run(DotElm.Host.Load image, services, stop.Token)
    try
        let rec reply () =
            let count =
                match Console.ReadLine() with
                | null -> None
                | "allocated" -> Some(GC.GetTotalAllocatedBytes true)
                | "held" -> Some(GC.GetTotalMemory true)
                | "waiting" when arrived.Wait(pause 20.) -> Some(GC.GetTotalMemory true)
                | "waiting" -> failwith "Not all requests reached their timer."
                | command -> failwith $"Unknown server command: {command}."
            count
            |> Option.iter (fun bytes ->
                printfn "%d" bytes
                reply ())
        reply ()
    finally
        stop.Cancel()
    wait running

let private assemble own folder =
    use listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    listener.Stop()
    let template = File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "Steady.elm"))
    let source = {
        Id = { Package = "app"; Name = [ "Main" ] }
        Path = "src/Main.elm"
        Text = template.Replace("LISTEN_PORT", string port)
    }
    Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
    File.WriteAllText(Path.Combine(folder, source.Path), source.Text)
    let image =
        Assembled.build id "SteadyServer" folder own [ source ] (Assembled.Run "Main.main")
        |> Result.defaultWith (Diagnostics.text >> failwith)
    let file = Path.Combine(folder, "server.dll")
    File.WriteAllBytes(file, image)
    file, port

let private get (client: HttpClient) path status = task {
    use! response = client.GetAsync(path: string)
    if int response.StatusCode <> status then failwith $"{path}: {response.StatusCode}, expected {status}."
    let! body = response.Content.ReadAsStringAsync()
    if path = "/quick" && body <> "ok" then failwith $"Unexpected quick answer: {body}."
}

let private withServer (file, port) work =
    let start = ProcessStartInfo(Environment.ProcessPath, RedirectStandardInput = true, RedirectStandardOutput = true)
    if Path.GetFileNameWithoutExtension start.FileName = "dotnet" then
        start.ArgumentList.Add(Assembly.GetExecutingAssembly().Location)
    for argument in [ "steady-server"; file ] do
        start.ArgumentList.Add argument
    start.Environment["DOTNET_PROCESSOR_COUNT"] <- "2"
    use server = Process.Start start
    use handler = new SocketsHttpHandler(UseProxy = false)
    use client = new HttpClient(handler, BaseAddress = Uri $"http://127.0.0.1:{port}", Timeout = pause 30.)
    try
        let rec ready attempts =
            if server.HasExited then failwith $"Server exited with {server.ExitCode}."
            try
                wait (get client "/quick" 200)
            with :? HttpRequestException when attempts > 0 ->
                Thread.Sleep 25
                ready (attempts - 1)
        ready 200
        for _ in 1..512 do
            wait (get client "/quick" 200)
        let bytes command =
            server.StandardInput.WriteLine(command: string)
            let line = wait (server.StandardOutput.ReadLineAsync().WaitAsync(pause 25.))
            match Int64.TryParse line with
            | true, count -> float count
            | _ -> failwith $"{command}: expected a byte count, got '{line}'."
        work client bytes
    finally
        if not server.HasExited then server.Kill()
        server.WaitForExit()

let private memory server =
    withServer server (fun client bytes ->
        let before = bytes "allocated"
        for _ in 1..quickCount do
            wait (get client "/quick" 200)
        let allocated = bytes "allocated" - before
        let before = bytes "held"
        let pending = Array.init waiting (fun _ -> client.GetAsync "/wait")
        let held = bytes "waiting" - before
        if Array.exists (fun (request: Task<_>) -> request.IsCompleted) pending then
            failwith "A waiting request finished before memory was measured."
        allocated / float quickCount, held / float waiting)

let private latencies client trouble =
    let watch = Stopwatch.StartNew()
    let beside = task {
        match trouble with
        | Some(path, status, interval) ->
            let mutable next = TimeSpan.Zero
            while watch.Elapsed < pause 3. do
                do! get client path status
                next <- next + interval
                let delay = min next (pause 3.) - watch.Elapsed
                if delay > TimeSpan.Zero then do! Task.Delay delay
        | None -> ()
    }
    let samples =
        [|
            while watch.Elapsed < pause 3. do
                let started = Stopwatch.GetTimestamp()
                wait (get client "/quick" 200)
                yield Stopwatch.GetElapsedTime(started).TotalMilliseconds
                Thread.Sleep 1
        |]
        |> Array.sort
    wait beside
    samples[samples.Length / 2], samples[(samples.Length * 99 + 99) / 100 - 1], Array.last samples

let private webTimes server =
    withServer server (fun client _ ->
        let quiet, fault, slow =
            [
                for _ in 1..3 ->
                    let quiet = latencies client None
                    let fault = latencies client (Some("/fault/1", 500, pause 1.))
                    let slow = latencies client (Some("/slow/10000000", 200, TimeSpan.Zero))
                    quiet, fault, slow
            ]
            |> List.unzip3
        let recursion = [ for _ in 1..3 -> latencies client (Some("/recursion/1", 500, pause 1.)) ]
        quiet, [ "fault", fault; "slow page", slow; "endless recursion", recursion ])

// Program, bytes per run, Elm median divided by the changing C# median (where there is one). The bytes are the same on
// every computer. The ratios are the highest of seven kinds of processor, which differ by up to thirteen times.
let private baseline =
    Map.ofList [
        "runArithmetic", (40L, Some 2.2)
        "runUpdate", (160L, Some 3.6)
        "runList", (80_008_272L, Some 69.2)
        "runListWithCore", (40L, Some 1.9)
        "runTree", (12_798_952L, None)
        "runDict", (19_338_368L, Some 35.5)
        "runDictOfStrings", (10_737_576L, Some 14.5)
        "runSet", (37_333_768L, Some 35.9)
        "runArray", (24_105_000L, Some 37.2)
        "runItems", (40_752_104L, Some 10.8)
        "runText", (19_751_448L, Some 4.7)
    ]

let private programRows () = [
    for found in Programs.steady () do
        let bytes, ratio = baseline[found.Name]
        let elm = found.Elm |> Array.map fst |> Programs.median
        yield $"{found.Name} bytes", float (Array.maxBy snd found.Elm |> snd), Some(float bytes * 1.1 + 1024.)
        yield $"{found.Name} Elm median (ms)", elm, None
        match ratio with
        | Some ratio ->
            let reference = Programs.median found.Changing
            yield $"{found.Name} C# median (ms)", reference, None
            yield $"{found.Name} Elm / C#", elm / reference, Some(ratio * 1.5)
        | None -> ()
]

let private webRows server =
    let allocated, held = memory server
    let quiet, trouble = webTimes server
    let maxTime (_, _, slowest) = slowest
    let times name (middle, p99, slowest) = [
        $"{name}: median (ms)", middle, None
        $"{name}: p99 (ms)", p99, None
        $"{name}: slowest (ms)", slowest, None
    ]
    [
        yield "Quick request bytes", allocated, Some(24_202. * 1.1)
        yield "Waiting request bytes held", held, Some(19_562. * 1.1)
        yield! times "quiet" (List.minBy maxTime quiet)
        for name, rounds in trouble do
            // The best round of each. A pause of the computer in a quiet round would hide the trouble beside it.
            let beside = List.minBy maxTime rounds
            // Both limited ratios are near 1; the rest is room for a shared computer.
            let limit =
                match name with
                | "fault" -> Some 5.
                | "slow page" -> Some 8.
                | _ -> None
            yield $"{name} / quiet", maxTime beside / maxTime (List.minBy maxTime quiet), limit
            yield! times name beside
    ]

let run own =
    let folder = Directory.CreateTempSubdirectory("dotelm-steady-").FullName
    try
        // Making the compiler with less C optimisation does not change the IL it gives the programs.
        Native.compilerWith "-O0" |> Host.run |> Result.defaultWith failwith |> ignore
        let rows = programRows () @ webRows (assemble own folder)
        printfn "| Check | Found | Limit | Holds |"
        printfn "| --- | ---: | ---: | :---: |"
        let mutable holds = true
        for name, found, limit in rows do
            let passed = limit |> Option.forall (fun limit -> found <= limit)
            holds <- holds && passed
            let ceiling = limit |> Option.map (sprintf "%.3f") |> Option.defaultValue "—"
            let verdict =
                if Option.isNone limit then "—"
                elif passed then "yes"
                else "no"
            printfn $"| {name} | %.3f{found} | {ceiling} | {verdict} |"
        if holds then 0 else 1
    finally
        Directory.Delete(folder, true)
