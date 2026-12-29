/// Executes generated value adapters through the same bounded process transport as compiled Bool replay.
module DotElm.Cli.TestWorker

open System
open System.Diagnostics
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json.Nodes
open DotElm
open DotElm.Programs

exception private ResourceLimit of string

let private text (value: string) : JsonNode = JsonValue.Create value
let private number (value: int) : JsonNode = JsonValue.Create value
let private object fields : JsonNode =
    let node = JsonObject()
    for name, value in fields do
        node.Add(name, value)
    node

let private failure kind message = object [ "workerFailure", text kind; "message", text message ]

type private OutputBudget(limit: int) =
    inherit TextWriter()
    let mutable bytes = 0
    let gate = obj ()
    let add count =
        lock gate (fun () ->
            bytes <- bytes + count
            if bytes > limit then raise (ResourceLimit "output limit exhausted during compiled execution"))
    override _.Encoding = Encoding.UTF8
    override _.Write(value: char) = add (Encoding.UTF8.GetByteCount(string value))
    override _.Write(value: string) = if not (isNull value) then add (Encoding.UTF8.GetByteCount value)
    override _.Write(buffer: char array, offset: int, count: int) =
        add (Encoding.UTF8.GetByteCount(buffer, offset, count))

/// For all the failing cases of one test together. Reaching it gives the same answer every time, unlike the time limit.
[<Literal>]
let private mostShrinks = 100000

/// Bytes of snapshots that one test may record.
[<Literal>]
let private mostRecorded = 1048576

type private Trace(limits: Verification.Limits, fuzz: bool) =
    /// The time this process has worked. Waiting for its turn on a busy computer is not the test's fault.
    let worked () = int64 Environment.CpuUsage.TotalTime.TotalMilliseconds
    let digest = IncrementalHash.CreateHash(HashAlgorithmName.SHA256)
    let mutable phase = if fuzz then "generation" else "evaluation"
    let mutable since = worked ()
    let mutable spent: Map<string, int64> = Map.empty
    let mutable generated = 0
    let mutable shrinks = 0
    let mutable stopped = ""
    let snapshots = JsonObject()
    let mutable recorded = 0
    let mutable conflict: string option = None
    let mutable fault: string option = None
    let spentIn () = worked () - since + (Map.tryFind phase spent |> Option.defaultValue 0L)
    let check () =
        let limit =
            match phase with
            | "generation" -> limits.FuzzMilliseconds
            // Shrinking stops by itself, and the whole test has a limit.
            | _ -> limits.EvaluationMilliseconds
        if spentIn () >= int64 limit then raise (ResourceLimit(phase + " time limit exhausted"))
    member _.Phase next =
        check ()
        spent <- spent.Add(phase, spentIn ())
        since <- worked ()
        phase <- next
    member _.Sample value =
        check ()
        generated <- generated + 1
        let bytes = Encoding.UTF8.GetBytes(value: string)
        if bytes.Length > limits.OutputBytes then
            raise (ResourceLimit "generated argument display exceeds the output limit")
        digest.AppendData(BitConverter.GetBytes bytes.Length)
        digest.AppendData bytes
    member _.Shrink() =
        if stopped = "" then
            if shrinks >= mostShrinks then stopped <- "steps"
            elif spentIn () >= int64 limits.ShrinkMilliseconds then stopped <- "time"
            else shrinks <- shrinks + 1
        stopped = ""
    member _.Record (name: string) (content: string) =
        recorded <- recorded + Encoding.UTF8.GetByteCount content
        if recorded > mostRecorded then
            raise (ResourceLimit "the test's snapshots are over 1 MiB; keep only what matters")
        match snapshots[name] with
        | null -> snapshots[name] <- text content
        | earlier when earlier.GetValue<string>() <> content -> conflict <- Some name
        | _ -> ()
    member _.Fault(error: ElmFault) = fault <- Some error.Message
    member _.Finish value =
        check ()
        object [
            "value", JsonNode.Parse(value: string)
            "generated", number generated
            "admitted", number generated
            "shrinks", number shrinks
            "stopped", text stopped
            "snapshots", snapshots
            "conflict", conflict |> Option.map text |> Option.defaultValue null
            "caseDigest", text (Convert.ToHexStringLower(digest.GetHashAndReset()))
            "fault", fault |> Option.map text |> Option.defaultValue null
        ]
    interface IDisposable with
        member _.Dispose() = digest.Dispose()

let private evaluate limits (values: ElmList<int64>) run =
    let words = values.ToArray()
    // The last two of the words that run a test are the seed that was asked for, and whether it is a fuzz test. Those
    // that ask what there is are fewer.
    let runs = words.Length >= 6
    use trace = new Trace(limits, runs && Array.last words = 1L)
    let log = DotElm.Core.Debugging.Log
    use budget = new OutputBudget(limits.OutputBytes)
    use _ = Printed.into budget
    try
        DotElm.Core.Testing.Seed <- if runs then words[words.Length - 2] else 0L
        DotElm.Core.Debugging.Log <- Action<string>(budget.WriteLine)
        DotElm.Core.Testing.Faulted <- Action<ElmFault>(trace.Fault)
        DotElm.Core.Testing.Recorded <- Action<string, string>(fun name content -> trace.Record name content)
        DotElm.Core.Testing.PhaseChanged <- Action<string>(trace.Phase)
        DotElm.Core.Testing.Sampled <- Action<string>(trace.Sample)
        DotElm.Core.Testing.Shrinking <- Func<bool>(trace.Shrink)
        try
            run () |> trace.Finish
        with
        | ResourceLimit message -> failure "resource" message
        | :? ElmFault as error -> failure "fault" error.Message
        | :? OutOfMemoryException -> failure "resource" "compiled execution exhausted the memory limit"
        | error -> failure "crash" (error.GetType().Name + ": " + error.Message)
    finally
        DotElm.Core.Debugging.Log <- log
        DotElm.Core.Testing.Faulted <- null
        DotElm.Core.Testing.PhaseChanged <- null
        DotElm.Core.Testing.Recorded <- null
        DotElm.Core.Testing.Sampled <- null
        DotElm.Core.Testing.Shrinking <- null
    |> fun node -> node.ToJsonString()

let serve console image limits = RuleRuns.valueWorker console image (evaluate limits)

let private arguments (limits: Verification.Limits) = [
    "--internal-value-replay"
    string limits.EvaluationMilliseconds
    string limits.MemoryBytes
    string limits.OutputBytes
    string limits.FuzzMilliseconds
    string limits.ShrinkMilliseconds
]

/// Starts a process for a program that is still being made.
let startEarly (limits: Verification.Limits) surroundings =
    new RuleRuns.Early(arguments limits, limits.MemoryBytes, limits.OutputBytes, surroundings)

/// Runs the tests of an image, and then of others, in one worker process for as long as it stays healthy. A test that
/// stops the process, or is stopped by a limit, takes that process with it. If others ran there before, it is tried
/// once more in a new one, because the memory they left behind may be what stopped it.
type Session
    (
        image: byte array,
        references: string list,
        limits: Verification.Limits,
        surroundings: Surroundings,
        ?early: RuleRuns.Early
    ) =
    let mutable image = image
    let mutable early = early
    let mutable current: RuleRuns.Worker option = None
    let mutable used = false
    let stop () =
        current |> Option.iter (fun worker -> (worker :> IDisposable).Dispose())
        current <- None
        used <- false
    /// Starting takes as long as it takes, however little time a test gets.
    let starting = max limits.EvaluationMilliseconds Verification.defaults.Limits.EvaluationMilliseconds
    let worker () =
        match current with
        | Some worker -> worker
        | None ->
            let made =
                new RuleRuns.Worker(
                    image,
                    arguments limits,
                    starting,
                    limits.MemoryBytes,
                    limits.OutputBytes,
                    references,
                    surroundings,
                    ?early = early
                )
            early <- None
            current <- Some made
            made
    let read (response: string) =
        try
            Ok(JsonNode.Parse response)
        with error ->
            Error(
                RuleRuns.WorkerFailure.Infrastructure(
                    "The generated adapter returned invalid evidence: " + error.Message
                )
            )
    member _.Fresh() = stop ()
    /// Goes on with this program, in the same process when that is well.
    member _.Take(next: byte array) =
        if not (Object.ReferenceEquals(next, image)) then
            image <- next
            match current with
            | Some worker when not (worker.GoesOnWith next) -> stop ()
            | _ -> ()
    member this.Run(words: int64 list) =
        let others = used
        let answer = worker().Attempt(List.toArray words, limits.EvaluationMilliseconds) |> Result.bind read
        used <- true
        let healthy =
            match answer with
            | Ok response -> isNull response["workerFailure"]
            | Error _ -> false
        if healthy then
            answer
        else
            stop ()
            if others then this.Run words else answer
    interface IDisposable with
        member _.Dispose() = stop ()
