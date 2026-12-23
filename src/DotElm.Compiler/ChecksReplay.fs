/// Unbounded compiled work belongs in a killable process, not on the resident compiler's stack.
module DotElm.Compiler.ChecksReplay

open System
open System.Threading
open System.IO
open System.Runtime.Loader
open System.Text.Json
open Axial
open Axial.Console
open Axial.FileSystem
open DotElm
open DotElm.Programs

let internal discarded = "__dotelm_assumptions_not_satisfied__"

let private inputs (values: int64 array) =
    Array.foldBack (fun n rest -> ElmList<int64>(n, rest)) values ElmList<int64>.Empty
let private fault (error: ElmFault) =
    let struct (line, column) = error.Start
    $"{error.Code}: {error.Found} at {error.Place}:{line}:{column}"

/// An implementation detail of the check host. It has no project loader and accepts only a generated replay image.
let worker (console: IConsole) image home methodName =
    try
        let context = new AssemblyLoadContext("isolated-property", true)
        use unload =
            { new IDisposable with
                member _.Dispose() = context.Unload()
            }
        use stream = Files.now (FileSystem.openRead image)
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
        console.WriteLine "ready"
        let mutable line = console.ReadLine()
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
            console.WriteLine(JsonSerializer.Serialize(failure |> Option.defaultValue ""))
            line <- console.ReadLine()
        0
    with error ->
        console.WriteErrorLine error.Message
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

let private seen = [ "PATH"; "HOME"; "DOTNET_ROOT"; "DOTNET_ROOT_X64"; "SystemRoot"; "TEMP"; "TMP" ]

let private chosen (forChildren: (string * string) list) = [
    for name in seen do
        match forChildren |> List.tryFind (fun (found, _) -> found = name) with
        | Some pair -> yield pair
        | None -> ()
]

/// A reply lists a whole suite, or shows two large values, so the limit on what a program prints is too small for it.
let private replyCharacters = 8 * 1024 * 1024

let private settings arguments (memoryBytes: int64) (outputBytes: int) (surroundings: Surroundings) =
    let host =
        match surroundings.ChecksHost with
        | None -> Path.Combine(AppContext.BaseDirectory, if OperatingSystem.IsWindows() then "dotelm.exe" else "dotelm")
        | Some value -> value
    let program, arguments =
        if OperatingSystem.IsWindows() then
            host, arguments
        else
            // A worker that crashes on purpose must not leave a core file.
            "/bin/sh", [ "-c"; "ulimit -c 0; exec \"$@\""; "check-replay"; host ] @ arguments
    {
        Program = program
        Arguments = arguments
        Environment = [
            yield! chosen surroundings.ForChildren
            "COMPlus_DbgEnableMiniDump", "0"
            yield! Limited.memory memoryBytes
        ]
        Names = surroundings.Names
        MemoryBytes = Some memoryBytes
        ReplyCharacters = replyCharacters
        ErrorBytes = int64 outputBytes
    }

let private failureOf =
    function
    | Ended.NoReplyInTime ->
        WorkerFailure.Timeout
            "compiled evaluation exceeded its per-property time limit; recursion or indirect calls need a bound"
    | Ended.TooMuchMemory -> WorkerFailure.Resource "compiled evaluation exceeded its memory limit"
    | Ended.TooMuchOutput -> WorkerFailure.Resource "compiled evaluation exceeded its output limit"
    | Ended.UnaskedLine -> WorkerFailure.Resource "compiled evaluation flooded its output channel"
    | Ended.NotStarted reason ->
        WorkerFailure.Infrastructure(
            "compiled replay worker unavailable; install dotelm or set DOTELM_CHECKS_HOST: " + reason
        )
    | Ended.Stopped _ ->
        WorkerFailure.Crash "compiled evaluation stopped unexpectedly; recursion or indirect calls need a bound"

/// A process that runs one generated image. After any failure every later attempt gives that failure.
type Worker
    (
        image: byte array,
        arguments: string list,
        timeout: int,
        memoryBytes: int64,
        outputBytes: int,
        references: string list,
        surroundings: Surroundings
    ) =
    let folder = Files.now (Files.newFolder "dotelm-replay-")
    let conversation =
        let path = Path.Combine(folder, "Replay.dll")
        Files.now (
            flow {
                do! FileSystem.writeAllBytes path image
                for reference in references do
                    do! FileSystem.copyFile reference (Path.Combine(folder, Path.GetFileName reference)) true
            }
        )
        Interlocked.Increment &processes |> ignore
        new Conversation(settings (arguments.Head :: path :: arguments.Tail) memoryBytes outputBytes surroundings)
    let mutable failed =
        match conversation.Hear timeout with
        | Ok "ready" -> None
        | Ok _ -> Some(WorkerFailure.Infrastructure "compiled replay worker sent an invalid greeting")
        | Error reason -> Some(failureOf reason)
    let fail reason =
        failed <- Some reason
        Error reason
    member _.Attempt(values: int64 array, limit: int) =
        match failed with
        | Some reason -> Error reason
        | None ->
            match conversation.Ask(JsonSerializer.Serialize values, limit) with
            | Error reason -> fail (failureOf reason)
            | Ok text ->
                try
                    Ok(JsonSerializer.Deserialize<string> text)
                with :? JsonException ->
                    let last = text.Substring(0, min 200 text.Length)
                    fail (
                        WorkerFailure.Crash
                            $"compiled evaluation stopped unexpectedly, and the last it said was: {last}"
                    )
    member _.Worked = conversation.Worked
    interface IDisposable with
        member _.Dispose() =
            (conversation :> IDisposable).Dispose()
            Files.now (FileSystem.deleteDirectory folder true)

type internal Client(image: byte array, home: string, methodName: string, timeout: int, surroundings: Surroundings) =
    let worker =
        new Worker(image, [ "--internal-check-replay"; home; methodName ], timeout, 268435456L, 16384, [], surroundings)
    member _.Attempt values =
        worker.Attempt(values, timeout)
        |> Result.map (fun failure -> if String.IsNullOrEmpty failure then None else Some failure)
        |> Result.mapError failureText
    member _.Worked = worker.Worked
    interface IDisposable with
        member _.Dispose() = (worker :> IDisposable).Dispose()

/// The entry is a generated value of this exact calling convention, not a method found by reflection.
let valueWorker (console: IConsole) image evaluate =
    let protocol = console.Out
    let folder = Path.GetDirectoryName(Path.GetFullPath image)
    AssemblyLoadContext.Default.add_Resolving (fun context name ->
        let path = Path.Combine(folder, name.Name + ".dll")
        if Files.exists path then context.LoadFromAssemblyPath path else null)
    use stream = Files.now (FileSystem.openRead image)
    let program = Host.Load stream
    protocol.WriteLine "ready"
    let mutable line = console.ReadLine()
    while not (isNull line) do
        let values = JsonSerializer.Deserialize<int64 array> line |> inputs
        let response =
            evaluate values (fun () ->
                program.Start()
                let run = program.Main :?> Fn<ElmList<int64>, string>
                run.Call values)
        protocol.WriteLine(JsonSerializer.Serialize(response: string))
        protocol.Flush()
        line <- console.ReadLine()
    0
