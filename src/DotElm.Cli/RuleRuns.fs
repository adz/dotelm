/// Unbounded compiled work belongs in a killable process, not on the resident compiler's stack.
module DotElm.Cli.RuleRuns

open System
open System.Threading
open System.IO
open System.Reflection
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

/// What came of several cases, run in order until one failed or their time was over. Of the `Ran` cases, `Met` met what
/// the rule assumes. A failure is that of the last case that ran.
type internal Batch = { Ran: int; Met: int; Failure: string option }

/// How long a worker goes on with the cases of one message. A message that takes much longer has a case that hangs.
[<Literal>]
let private BatchMilliseconds = 100L

/// Runs cases in order: the first always, and others while there is time.
let internal runBatch (clock: Elapsed.Elapsed) (attempt: 'values -> string option) (cases: 'values array) : Batch =
    let started = clock ()
    let rec go ran met =
        if ran = cases.Length || ran > 0 && clock () - started >= BatchMilliseconds then
            { Ran = ran; Met = met; Failure = None }
        else
            match attempt cases[ran] with
            | None -> go (ran + 1) (met + 1)
            | Some reason when reason = discarded -> go (ran + 1) met
            | Some reason -> { Ran = ran + 1; Met = met + 1; Failure = Some reason }
    go 0 0

/// A rule of an image, and what its inputs must meet.
type private Rule = { Run: Func<ElmList<int64>, bool>; Guard: Func<ElmList<int64>, bool> option; Forget: unit -> unit }

/// Finds the rules of an image by name. One image has the rules of a whole check, and each question names its own.
let private rulesIn (assembly: Assembly) (home: string) =
    let methodOf (name: string) =
        let found = assembly.GetType(home).GetMethod name
        if isNull found then None else Some(found.CreateDelegate<Func<ElmList<int64>, bool>>())
    let known = Collections.Generic.Dictionary<string, Rule>()
    let forget = Unfinished.forgetIn assembly
    fun name ->
        match known.TryGetValue name with
        | true, rule -> rule
        | _ ->
            let rule = { Run = (methodOf name).Value; Guard = methodOf (name + "_eligible"); Forget = forget }
            known[name] <- rule
            rule

/// What the compiler writes in place of a call that breaks a `requires` (`Proof/Sampling.elm`). The value of the case
/// needs that call, so no program can make it, and the case says nothing about the rule.
let private cannotBeMade (error: ElmFault) =
    error.Code = "F006" && error.Found = "Debug.todo: no program can make this value"

/// Why the rule fails for a case, if it does.
let private tryCase rule values =
    try
        let values = inputs values
        let admissible =
            try
                rule.Guard |> Option.forall (fun guard -> guard.Invoke values)
            with :? ElmFault ->
                rule.Forget()
                false
        if not admissible then Some discarded
        elif rule.Run.Invoke values then None
        else Some "returned False in compiled code"
    with :? ElmFault as error ->
        rule.Forget()
        if cannotBeMade error then Some discarded else Some(fault error)

/// Runs cases of a rule in this process, which nothing can stop.
let internal runHere (assembly: Assembly) (home: string) (name: string) : int64 array array -> Batch =
    let rule = rulesIn assembly home name
    runBatch Elapsed.live (tryCase rule)

/// The module that the compiler made for the rules, whose name nothing in the project has.
let internal homeOf (assembly: Assembly) =
    assembly.GetTypes()
    |> Array.map _.Name
    |> Array.find (fun name -> name.StartsWith("DotElmChecks", StringComparison.Ordinal))

/// Starts the message that gives a worker its next program. What comes after it is where that is. No rule has this
/// name.
let private next = "next: "

/// Nothing uses the programs that a worker had before, but .NET only notices that when it needs a lot of memory.
let private forgetOthers loaded = if loaded % 10 = 0 then GC.Collect()

/// An implementation detail of the check host. It has no project loader and accepts only generated replay images, one
/// after the other.
let worker (console: IConsole) image =
    let load path =
        let context = new AssemblyLoadContext("isolated-property", true)
        use stream = Files.now (FileSystem.openRead path)
        let assembly = context.LoadFromStream stream
        let program = assembly.GetType("Image").GetConstructor(Type.EmptyTypes).Invoke([||]) :?> ElmImage
        let rule = rulesIn assembly (homeOf assembly)
        let eager =
            try
                program.Start()
                None
            with :? ElmFault as error ->
                Some(fault error)
        console.WriteLine "ready"
        context, (fun name values -> eager |> Option.orElseWith (fun () -> tryCase (rule name) values))
    try
        let mutable loaded = 1
        let mutable context, attempt = load image
        let mutable line = console.ReadLine()
        while not (isNull line) do
            if line.StartsWith(next, StringComparison.Ordinal) then
                context.Unload()
                loaded <- loaded + 1
                forgetOthers loaded
                let following, attempting = load (line.Substring next.Length)
                context <- following
                attempt <- attempting
            else
                let space = line.IndexOf ' '
                let attempt, cases = attempt (line.Substring(0, space)), line.Substring(space + 1)
                // Several cases, or one.
                if cases.StartsWith("[[", StringComparison.Ordinal) then
                    let batch = JsonSerializer.Deserialize<int64 array array> cases |> runBatch Elapsed.live attempt
                    let failure = batch.Failure |> Option.defaultValue "" |> JsonSerializer.Serialize
                    console.WriteLine $"{batch.Ran} {batch.Met} {failure}"
                else
                    let failure = JsonSerializer.Deserialize<int64 array> cases |> attempt
                    console.WriteLine(JsonSerializer.Serialize(failure |> Option.defaultValue ""))
            line <- console.ReadLine()
        0
    with error ->
        console.WriteErrorLine(string error)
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
            // Measuring what is worth more work pays off after minutes, and most of these run for a second.
            "DOTNET_TieredPGO", "0"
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

/// What a process is told instead of a path, when it starts before there is an image.
let private later = "-"

/// A process that is started before its image is there, because starting takes a while. The first worker that needs one
/// has it.
type Early(arguments: string list, memoryBytes: int64, outputBytes: int, surroundings: Surroundings) =
    let conversation =
        Interlocked.Increment &processes |> ignore
        new Conversation(settings (arguments.Head :: later :: arguments.Tail) memoryBytes outputBytes surroundings)
    let mutable isFree = true
    member internal _.Take() =
        isFree <- false
        conversation
    interface IDisposable with
        member _.Dispose() = if isFree then (conversation :> IDisposable).Dispose()

/// A process that runs one generated image at a time. After any failure every later attempt gives that failure.
type Worker
    (
        image: byte array,
        arguments: string list,
        timeout: int,
        memoryBytes: int64,
        outputBytes: int,
        references: string list,
        surroundings: Surroundings,
        ?early: Early
    ) =
    let mutable image = image
    let mutable hadOthers = false
    let folder = Files.now (Files.newFolder "dotelm-replay-")
    let path = Path.Combine(folder, "Replay.dll")
    let conversation =
        Files.now (
            flow {
                do! FileSystem.writeAllBytes path image
                for reference in references do
                    do! Files.copyContent reference (Path.Combine(folder, Path.GetFileName reference))
            }
        )
        match early with
        | Some early -> early.Take()
        | None ->
            Interlocked.Increment &processes |> ignore
            new Conversation(settings (arguments.Head :: path :: arguments.Tail) memoryBytes outputBytes surroundings)
    let mutable failed =
        let greeting = conversation.Hear timeout
        let greeting =
            if early.IsSome then greeting |> Result.bind (fun _ -> conversation.Ask(path, timeout)) else greeting
        match greeting with
        | Ok "ready" -> None
        | Ok _ -> Some(WorkerFailure.Infrastructure "compiled replay worker sent an invalid greeting")
        | Error reason -> Some(failureOf reason)
    let fail reason =
        failed <- Some reason
        Error reason
    /// Whether it can be asked more.
    member _.IsWell = failed.IsNone
    member internal _.Runs(other: byte array) = Object.ReferenceEquals(image, other)
    /// Whether it ran other programs before this one, whose memory may be what stops it.
    member internal _.HadOthers = hadOthers
    member internal _.Ask(question: string, limit: int, read: string -> 'answer) =
        match failed with
        | Some reason -> Error reason
        | None ->
            match conversation.Ask(question, limit) with
            | Error reason -> fail (failureOf reason)
            | Ok text ->
                try
                    Ok(read text)
                with
                | :? JsonException
                | :? FormatException ->
                    let last = text.Substring(0, min 200 text.Length)
                    fail (
                        WorkerFailure.Crash
                            $"compiled evaluation stopped unexpectedly, and the last it said was: {last}"
                    )
    member this.Attempt(values: int64 array, limit: int) =
        this.Ask(JsonSerializer.Serialize values, limit, (fun text -> JsonSerializer.Deserialize<string> text))
    /// Runs another program from now on, if the process can: starting one takes longer than most tests do.
    member _.GoesOnWith(following: byte array) =
        failed.IsNone
        && (image <- following
            hadOthers <- true
            Files.now (FileSystem.writeAllBytes path image)
            match conversation.Ask(next + path, timeout) with
            | Ok "ready" -> true
            | Ok _ ->
                failed <- Some(WorkerFailure.Infrastructure "compiled replay worker sent an invalid greeting")
                false
            | Error reason ->
                failed <- Some(failureOf reason)
                false)
    member _.Worked = conversation.Worked
    interface IDisposable with
        member _.Dispose() =
            (conversation :> IDisposable).Dispose()
            Files.now (FileSystem.deleteDirectory folder true)

/// The processes that run rules. To start one takes longer than most rules do, so each runs one program after the
/// other. One that failed is not used again.
type internal Workers(timeout: int, surroundings: Surroundings) =
    let free = ResizeArray<Worker>()
    /// With more than these at rest, their memory costs more than starting another.
    let most = OwnThreads.perProcessor surroundings (fun processors -> 2 * processors)
    let start image = new Worker(image, [ "--internal-check-replay" ], timeout, 268435456L, 16384, [], surroundings)
    let give (worker: Worker) =
        let isKept =
            lock free (fun () ->
                let isKept = worker.IsWell && free.Count < most
                if isKept then free.Add worker
                isKept)
        if not isKept then (worker :> IDisposable).Dispose()
    let take image =
        let found =
            lock free (fun () ->
                if free.Count = 0 then
                    None
                else
                    let place = max 0 (free.FindIndex(fun worker -> worker.Runs image))
                    let worker = free[place]
                    free.RemoveAt place
                    Some worker)
        match found with
        | None -> start image
        | Some worker when worker.Runs image || worker.GoesOnWith image -> worker
        | Some worker ->
            give worker
            start image
    /// Lets one of them work for this program. When it fails and ran others before, the work is done again in a new
    /// one.
    member _.With (image: byte array) (work: Worker -> 'answer) : 'answer =
        let worker = take image
        let answer = work worker
        let isUnsure = not worker.IsWell && worker.HadOthers
        give worker
        if isUnsure then
            let another = start image
            let answer = work another
            give another
            answer
        else
            answer
    interface IDisposable with
        member _.Dispose() =
            let all = lock free (fun () -> free.ToArray())
            // Waiting for one process to end takes a while, so all of them end together.
            all |> OwnThreads.map (max 1 all.Length) (fun worker -> (worker :> IDisposable).Dispose()) |> ignore

/// Asks a worker about one rule.
type internal Client(worker: Worker, methodName: string, timeout: int) =
    let batch (text: string) =
        match text.Split(' ', 3) with
        | [| ran; met; failure |] ->
            let failure = JsonSerializer.Deserialize<string> failure
            { Ran = Int32.Parse ran; Met = Int32.Parse met; Failure = if failure = "" then None else Some failure }
        | _ -> raise (FormatException())
    member _.Attempt(values: int64 array) =
        let question = methodName + " " + JsonSerializer.Serialize values
        worker.Ask(question, timeout, (fun text -> JsonSerializer.Deserialize<string> text))
        |> Result.map (fun failure -> if String.IsNullOrEmpty failure then None else Some failure)
        |> Result.mapError failureText
    member _.AttemptMany(cases: int64 array array) =
        let question = methodName + " " + JsonSerializer.Serialize cases
        worker.Ask(question, timeout + int BatchMilliseconds, batch) |> Result.mapError failureText

/// The programs of one check that answer questions. To start one takes longer than most answers do, so they are used
/// again. One that failed is not.
type internal Reused<'program when 'program :> IDisposable>(start: unit -> 'program, isWell: 'program -> bool) =
    let free = Collections.Concurrent.ConcurrentBag<'program>()
    member _.Take() =
        match free.TryTake() with
        | true, program -> program
        | _ -> start ()
    member _.Give(program: 'program) = if isWell program then free.Add program else program.Dispose()
    interface IDisposable with
        member _.Dispose() =
            for program in free do
                program.Dispose()

/// The entry is a generated value of this exact calling convention, not a method found by reflection.
let valueWorker (console: IConsole) image evaluate =
    let protocol = console.Out
    let image =
        if image = later then
            protocol.WriteLine "ready"
            protocol.Flush()
            console.ReadLine()
        else
            image
    let folder = Path.GetDirectoryName(Path.GetFullPath image)
    AssemblyLoadContext.Default.add_Resolving (fun context name ->
        let path = Path.Combine(folder, name.Name + ".dll")
        if Files.exists path then context.LoadFromAssemblyPath path else null)
    let mutable loaded = 0
    let load path =
        loaded <- loaded + 1
        forgetOthers loaded
        use stream = Files.now (FileSystem.openRead path)
        let program = Host.Load stream
        DotElm.Core.Testing.Program <- program.GetType().Assembly
        protocol.WriteLine "ready"
        protocol.Flush()
        program, Unfinished.forgetIn (program.GetType().Assembly)
    let mutable program, forget = load image
    let mutable line = console.ReadLine()
    while not (isNull line) do
        if line.StartsWith(next, StringComparison.Ordinal) then
            let following, forgetting = load (line.Substring next.Length)
            program <- following
            forget <- forgetting
        else
            let values = JsonSerializer.Deserialize<int64 array> line |> inputs
            forget ()
            let running = program
            let response =
                evaluate values (fun () ->
                    running.Start()
                    let run = running.Main :?> Fn<ElmList<int64>, string>
                    run.Call values)
            protocol.WriteLine(JsonSerializer.Serialize(response: string))
            protocol.Flush()
        line <- console.ReadLine()
    0
