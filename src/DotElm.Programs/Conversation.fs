namespace DotElm.Programs

open System
open System.Diagnostics
open System.Text
open Axial
open Axial.Process

/// Why a program can no longer be asked anything.
[<RequireQualifiedAccess>]
type Ended =
    | NoReplyInTime
    | TooMuchMemory
    /// It printed more than it may.
    | TooMuchOutput
    /// It printed a line that nobody had asked for.
    | UnaskedLine
    | NotStarted of string
    | Stopped of string

type Conversing = {
    Program: string
    Arguments: string list
    /// Everything it can see of the environment. Nothing of this program's own reaches it otherwise.
    Environment: (string * string) list
    /// The environment variable names of this process, which the child is started without.
    Names: string list
    /// Looked at while waiting for a reply.
    MemoryBytes: int64 option
    ReplyCharacters: int
    ErrorBytes: int64
}

/// What a program has used since it started.
type Used = { Memory: int64; Processor: TimeSpan }

module Used =
    let by (identifier: int) =
        try
            use running = Process.GetProcessById identifier
            { Memory = running.WorkingSet64; Processor = running.TotalProcessorTime }
        with
        | :? ArgumentException
        | :? InvalidOperationException
        | :? ComponentModel.Win32Exception -> { Memory = 0L; Processor = TimeSpan.Zero }

    /// How much longer than its own time work may take, when it only waits, or waits for its turn on a busy computer.
    let patience = 6.

/// Settings for a .NET program with little memory and a time of its own: its memory is cleaned by the thread that
/// works, and in large steps. Nearly full, it would otherwise spend its time on cleaning.
module Limited =
    let memory (bytes: int64) = [
        "DOTNET_GCHeapHardLimit", "0x" + Convert.ToString(bytes, 16)
        "DOTNET_GCgen0size", "0x4000000"
        "DOTNET_gcConcurrent", "0"
        "DOTNET_gcServer", "0"
    ]

/// A program that stays running and answers each question it is given with one line, or with all lines up to
/// `lastLine`, which is not a part of the answer.
/// Once it has ended, every question gives the reason.
type Conversation(settings: Conversing, ?usedBy: int -> Used, ?lastLine: string) =
    let usedBy = defaultArg usedBy Used.by
    let now (made: Flow<unit, Never, 'value>) =
        match made |> Flow.run () with
        | Exit.Success value -> value
        | Exit.Failure cause -> failwith (string cause)
    let questions: Queue<byte array> = now (Queue.unbounded ())
    let replies: Queue<string> = now (Queue.bounded 1)
    /// The number of its process, from the moment that there is one.
    let started: Deferred<Ended, int> = now (Deferred.make ())
    /// Fails once, with the first reason there is. The program is stopped by that too.
    let ended: Deferred<Ended, Never> = now (Deferred.make ())
    let finish reason = Deferred.failNow reason ended |> ignore
    let program =
        let set given (name, value) =
            match value with
            | Some value -> Process.environment name value given
            | None -> Process.removeEnvironment name given
        let hidden = [ for name in settings.Names -> name, None ]
        let given = [ for name, value in settings.Environment -> name, Some value ]
        let give reply =
            match Queue.tryOffer reply replies with
            | QueueTryOfferResult.Accepted -> ()
            | _ -> finish Ended.UnaskedLine
        /// The lines of an answer that has not ended yet.
        let sofar = StringBuilder()
        let heard line =
            match lastLine with
            | None -> give line
            | Some last when line = last ->
                let reply = string sofar
                sofar.Clear() |> ignore
                give reply
            | Some _ ->
                sofar.Append(line).Append '\n' |> ignore
                if sofar.Length > settings.ReplyCharacters then finish Ended.TooMuchOutput
        (Process.commandArgs settings.Program settings.Arguments, hidden @ given)
        ||> List.fold set
        |> Process.stdinFrom (InputSource.Stream(FlowStream.fromDequeue questions))
        |> Process.maxLineLength settings.ReplyCharacters
        |> Process.maxOutputBytes None (Some settings.ErrorBytes)
        |> Process.onStarted (fun running -> Deferred.succeed running.ProcessId started |> Flow.ignore)
        |> Process.streamStdoutLines
        |> ProcessStream.runForEach heard
        |> Flow.mapError (function
            | ProcessError.StartFailed failure -> Ended.NotStarted failure.Message
            | ProcessError.OutputTooLarge _
            | ProcessError.LineTooLong _ -> Ended.TooMuchOutput
            | problem -> Ended.Stopped(string problem))
        |> Flow.bind (fun _ -> Flow.fail (Ended.Stopped "it ended"))
        |> Flow.onExit (function
            | Exit.Failure(Cause.Fail reason) -> Deferred.fail reason ended |> Flow.ignore
            | exit -> Deferred.fail (Ended.Stopped(string exit)) ended |> Flow.ignore)
    let running = program |> Flow.race (Deferred.await ended) |> App.start ProcessHostEnvironment.live

    let reasonItEnded: Flow<unit, Ended, string> = Deferred.await ended |> Flow.map Never.absurd
    /// Fails when it uses more memory or time of its own than it may, and never succeeds. One look at the memory proves
    /// nothing: for an instant after its start, Linux can report that of the program that started it.
    let watch (time: TimeSpan) : Flow<unit, Ended, string> = flow {
        let! identifier = Deferred.await started
        let most = settings.MemoryBytes |> Option.defaultValue Int64.MaxValue
        let already = (usedBy identifier).Processor
        let before, reason = ref false, ref None
        while reason.Value.IsNone do
            let used = usedBy identifier
            let over = used.Memory > most
            if over && before.Value then reason.Value <- Some Ended.TooMuchMemory
            elif used.Processor - already > time then reason.Value <- Some Ended.NoReplyInTime
            before.Value <- over
            do! Flow.sleep (TimeSpan.FromMilliseconds 10.)
        return! Flow.fail reason.Value.Value
    }

    /// The next line it prints, which it may do without being asked when it has just started. Only the time that it
    /// works itself is counted, so that a busy computer does not change the answer.
    member _.Hear(milliseconds: int) : Result<string, Ended> =
        let time = TimeSpan.FromMilliseconds(float milliseconds)
        Dequeue.take replies
        |> Flow.race reasonItEnded
        |> Flow.race (watch time)
        |> Flow.timeout (time * Used.patience) Ended.NoReplyInTime
        |> Flow.recover (fun reason -> flow {
            finish reason
            // It may have answered just before it ended.
            match! Dequeue.poll replies with
            | Some reply -> return reply
            | None -> return! reasonItEnded
        })
        |> Flow.run ()
        |> Exit.toResult

    member this.Ask(question: string, milliseconds: int) : Result<string, Ended> =
        match Deferred.poll ended |> now with
        | Some(Exit.Failure(Cause.Fail reason)) -> Error reason
        | _ ->
            Queue.tryOffer (Encoding.UTF8.GetBytes(question + "\n")) questions |> ignore
            this.Hear milliseconds

    /// Whether it can be asked more.
    member _.IsWell = (Deferred.poll ended |> now).IsNone

    /// How long it has worked since it started. Nothing once it has ended.
    member _.Worked: TimeSpan =
        match Deferred.poll started |> now with
        | Some(Exit.Success identifier) -> (usedBy identifier).Processor
        | _ -> TimeSpan.Zero

    interface IDisposable with
        member _.Dispose() =
            finish (Ended.Stopped "it is no longer needed")
            running.StopAndWait(TimeSpan.FromSeconds 30.) |> ignore
