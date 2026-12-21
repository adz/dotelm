/// Unbounded compiled work belongs in a killable process, not on the resident compiler's stack.
module DotElm.Compiler.ChecksReplay

open System
open System.Diagnostics
open System.Collections.Concurrent
open System.Text
open System.Threading
open System.IO
open System.Runtime.Loader
open System.Text.Json
open DotElm

let internal discarded = "__dotelm_assumptions_not_satisfied__"

let private inputs (values: int64 array) =
    Array.foldBack (fun n rest -> ElmList<int64>(n, rest)) values ElmList<int64>.Empty
let private fault (error: ElmFault) =
    let struct (line, column) = error.Start
    $"{error.Code}: {error.Found} at {error.Place}:{line}:{column}"

/// An implementation detail of the check host. It has no project loader and accepts only a generated replay image.
let worker image home methodName =
    try
        let context = new AssemblyLoadContext("isolated-property", true)
        use unload =
            { new IDisposable with
                member _.Dispose() = context.Unload()
            }
        use stream = File.OpenRead image
        let assembly = context.LoadFromStream stream
        let program = assembly.GetType("Image").GetConstructor(Type.EmptyTypes).Invoke([||]) :?> ElmImage
        let run = assembly.GetType(home).GetMethod(methodName).CreateDelegate<Func<ElmList<int64>, bool>>()
        let guard = assembly.GetType(home).GetMethod(methodName + "_eligible")
        let guard = if isNull guard then None else Some(guard.CreateDelegate<Func<ElmList<int64>, bool>>())
        let eager =
            try
                program.Start()
                None
            with :? ElmFault as error ->
                Some(fault error)
        Console.WriteLine "ready"
        let mutable line = Console.ReadLine()
        while not (isNull line) do
            let values = JsonSerializer.Deserialize<int64 array> line
            let failure =
                match eager with
                | Some error -> Some error
                | None ->
                    try
                        let values = inputs values
                        let admissible =
                            try
                                guard |> Option.forall (fun g -> g.Invoke values)
                            with :? ElmFault ->
                                false
                        if not admissible then Some discarded
                        elif run.Invoke values then None
                        else Some "returned False in compiled code"
                    with :? ElmFault as error ->
                        Some(fault error)
            Console.WriteLine(JsonSerializer.Serialize(failure |> Option.defaultValue ""))
            line <- Console.ReadLine()
        0
    with error ->
        Console.Error.WriteLine error.Message
        2

[<RequireQualifiedAccess>]
type WorkerFailure =
    | Timeout of string
    | Resource of string
    | Crash of string
    | Infrastructure of string

let failureText =
    function
    | WorkerFailure.Timeout reason
    | WorkerFailure.Resource reason
    | WorkerFailure.Crash reason
    | WorkerFailure.Infrastructure reason -> reason

let mutable private processes = 0

/// How many worker processes this one has started.
let started () = Volatile.Read &processes

let private launch arguments =
    let host =
        match Environment.GetEnvironmentVariable "DOTELM_CHECKS_HOST" with
        | null
        | "" -> Path.Combine(AppContext.BaseDirectory, if OperatingSystem.IsWindows() then "dotelm.exe" else "dotelm")
        | value -> value
    let start =
        ProcessStartInfo(
            RedirectStandardInput = true,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            UseShellExecute = false
        )
    if OperatingSystem.IsWindows() then
        start.FileName <- host
    else
        start.FileName <- "/bin/sh"
        for argument in [ "-c"; "ulimit -c 0; exec \"$@\""; "check-replay"; host ] do
            start.ArgumentList.Add argument
    for argument in arguments do
        start.ArgumentList.Add argument
    start.Environment.Clear()
    for name in [ "PATH"; "HOME"; "DOTNET_ROOT"; "DOTNET_ROOT_X64"; "SystemRoot"; "TEMP"; "TMP" ] do
        match Environment.GetEnvironmentVariable name with
        | null -> ()
        | value -> start.Environment[name] <- value
    start.Environment["DOTNET_gcServer"] <- "0"
    start.Environment["COMPlus_DbgEnableMiniDump"] <- "0"
    start

let private descendants identifier =
    let rec visit identifier = [
        let path = $"/proc/{identifier}/task/{identifier}/children"
        let children =
            try
                if File.Exists path then
                    File.ReadAllText(path).Split(' ', StringSplitOptions.RemoveEmptyEntries)
                else
                    [||]
            with :? IOException -> [||]
        for child in children do
            match Int32.TryParse child with
            | true, child ->
                yield! visit child
                yield child
            | _ -> ()
    ]
    visit identifier

/// The most a reply may hold. It lists a whole suite, or shows two large values, so the limit on what a program prints
/// is too small for it.
let private replyBytes = 8 * 1024 * 1024

/// One killable transport for all generated adapters. Replies and errors are bounded before their lines are kept.
type Worker
    (
        image: byte array,
        arguments: string list,
        timeout: int,
        memoryBytes: int64,
        outputBytes: int,
        references: string list
    ) =
    let folder = Directory.CreateTempSubdirectory("dotelm-replay-")
    let child = new Process()
    let replies = new BlockingCollection<string>(1)
    let gate = obj ()
    let mutable failed: WorkerFailure option = None
    let mutable started = false
    let mutable stopped = false
    let pumps = ResizeArray<Thread>()
    let fail reason = lock gate (fun () -> if failed.IsNone then failed <- Some reason)
    let stop () =
        if started && not stopped then
            stopped <- true
            let children = descendants child.Id
            let kill (running: Process) =
                try
                    if not running.HasExited then running.Kill true
                with
                | :? InvalidOperationException
                | :? System.ComponentModel.Win32Exception -> ()
            for identifier in children do
                try
                    use running = Process.GetProcessById identifier in kill running
                with :? ArgumentException ->
                    ()
            kill child
            try
                child.WaitForExit()
            with :? InvalidOperationException ->
                ()
            for identifier in children do
                try
                    use running = Process.GetProcessById identifier in running.WaitForExit(1000) |> ignore
                with
                | :? ArgumentException
                | :? InvalidOperationException -> ()
    let pump (reader: StreamReader) protocol =
        // A thread of its own: the prover can keep every shared one busy for longer than a reply may take.
        let read () =
            // Read one decoded character: StreamReader.Read(buffer, count) can wait to fill count on a live pipe.
            let buffer = Array.zeroCreate<char> 1
            let line = StringBuilder()
            let most = if protocol then replyBytes else outputBytes
            let mutable output = 0
            try
                let mutable count = reader.Read(buffer, 0, buffer.Length)
                while count > 0 && not stopped do
                    let bytes = Encoding.UTF8.GetByteCount(buffer, 0, count)
                    output <- output + bytes
                    if output > most then
                        fail (WorkerFailure.Resource "compiled evaluation exceeded its output limit")
                    elif protocol then
                        for index in 0 .. count - 1 do
                            match buffer[index] with
                            | '\n' ->
                                if not (replies.TryAdd(line.ToString().TrimEnd('\r'))) then
                                    fail (WorkerFailure.Resource "compiled evaluation flooded its output channel")
                                line.Clear() |> ignore
                                output <- 0
                            | value -> line.Append value |> ignore
                    count <- reader.Read(buffer, 0, buffer.Length)
            with
            | :? IOException
            | :? ObjectDisposedException -> ()
        let thread = Thread(read, IsBackground = true)
        thread.Start()
        thread
    let receive timeout =
        let clock = Stopwatch.StartNew()
        let mutable reply = null
        while isNull reply && failed.IsNone && clock.ElapsedMilliseconds < int64 timeout do
            let mutable next = null
            if replies.TryTake(&next, 10) then
                reply <- next
            elif child.HasExited then
                fail (
                    WorkerFailure.Crash
                        "compiled evaluation stopped unexpectedly; recursion or indirect calls need a bound"
                )
            else
                child.Refresh()
                if child.WorkingSet64 > memoryBytes then
                    fail (WorkerFailure.Resource "compiled evaluation exceeded its memory limit")
        if isNull reply && failed.IsNone then
            fail (
                WorkerFailure.Timeout
                    "compiled evaluation exceeded its per-property time limit; recursion or indirect calls need a bound"
            )
        match failed with
        | Some reason ->
            stop ()
            Error reason
        | None -> Ok reply
    do
        try
            let path = Path.Combine(folder.FullName, "Replay.dll")
            File.WriteAllBytes(path, image)
            for reference in references do
                File.Copy(reference, Path.Combine(folder.FullName, Path.GetFileName reference), true)
            let arguments = arguments.Head :: path :: arguments.Tail
            let start = launch arguments
            start.Environment["DOTNET_GCHeapHardLimit"] <- "0x" + Convert.ToString(memoryBytes, 16)
            child.StartInfo <- start
            Interlocked.Increment &processes |> ignore
            started <- child.Start()
            if not started then
                fail (WorkerFailure.Infrastructure "compiled replay worker did not start")
            else
                pumps.Add(pump child.StandardOutput true)
                pumps.Add(pump child.StandardError false)
                match receive timeout with
                | Ok "ready" -> ()
                | Ok _ -> fail (WorkerFailure.Infrastructure "compiled replay worker sent an invalid greeting")
                | Error _ -> ()
        with error ->
            fail (
                WorkerFailure.Infrastructure(
                    "compiled replay worker unavailable; install dotelm or set DOTELM_CHECKS_HOST: " + error.Message
                )
            )
    member _.Attempt(values: int64 array, limit: int) =
        match failed with
        | Some reason -> Error reason
        | None ->
            try
                child.StandardInput.WriteLine(JsonSerializer.Serialize values)
                child.StandardInput.Flush()
                receive limit |> Result.map (fun text -> JsonSerializer.Deserialize<string> text)
            with error ->
                let reason = WorkerFailure.Crash("compiled replay worker stopped: " + error.Message)
                fail reason
                stop ()
                Error reason
    interface IDisposable with
        member _.Dispose() =
            stop ()
            for pump in pumps do
                pump.Join 1000 |> ignore
            child.Dispose()
            replies.Dispose()
            Directory.Delete(folder.FullName, true)

type internal Client(image: byte array, home: string, methodName: string, timeout: int) =
    let worker = new Worker(image, [ "--internal-check-replay"; home; methodName ], timeout, 268435456L, 16384, [])
    member _.Attempt values =
        worker.Attempt(values, timeout)
        |> Result.map (fun failure -> if String.IsNullOrEmpty failure then None else Some failure)
        |> Result.mapError failureText
    interface IDisposable with
        member _.Dispose() = (worker :> IDisposable).Dispose()

/// The entry is a generated value of this exact calling convention, not a method found by reflection.
let valueWorker image evaluate =
    let protocol = Console.Out
    let folder = Path.GetDirectoryName(Path.GetFullPath image)
    AssemblyLoadContext.Default.add_Resolving (fun context name ->
        let path = Path.Combine(folder, name.Name + ".dll")
        if File.Exists path then context.LoadFromAssemblyPath path else null)
    use stream = File.OpenRead image
    let program = Host.Load stream
    protocol.WriteLine "ready"
    let mutable line = Console.ReadLine()
    while not (isNull line) do
        let values = JsonSerializer.Deserialize<int64 array> line |> inputs
        let response =
            evaluate values (fun () ->
                program.Start()
                let run = program.Main :?> Fn<ElmList<int64>, string>
                run.Call values)
        protocol.WriteLine(JsonSerializer.Serialize(response: string))
        protocol.Flush()
        line <- Console.ReadLine()
    0
