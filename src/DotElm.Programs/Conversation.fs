namespace DotElm.Programs

open System
open System.Collections.Concurrent
open System.Diagnostics
open System.Text
open System.Threading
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
    /// Looked at while waiting for a reply.
    MemoryBytes: int64 option
    ReplyCharacters: int
    ErrorBytes: int64
}

/// A program that stays running and answers each line it is given with one line.
/// Once it has ended, every question gives the reason.
type Conversation(settings: Conversing) =
    let valueOf (exit: Exit<'value, Never>) =
        match exit with
        | Exit.Success value -> value
        | Exit.Failure cause -> failwith (string cause)
    let questions = (Queue.unbounded (): Flow<unit, Never, Queue<byte array>>) |> Flow.run () |> valueOf
    let replies = new BlockingCollection<string>(1)
    let stop = new CancellationTokenSource()
    let mutable ended: Ended option = None
    let mutable identifier = 0
    let finish reason =
        Interlocked.CompareExchange(&ended, Some reason, None) |> ignore
        stop.Cancel()
    let talking =
        let set started (name, value) =
            match value with
            | Some value -> Process.environment name value started
            | None -> Process.removeEnvironment name started
        let hidden = [ for name in Environment.GetEnvironmentVariables().Keys -> string name, None ]
        let given = [ for name, value in settings.Environment -> name, Some value ]
        (Process.commandArgs settings.Program settings.Arguments, hidden @ given)
        ||> List.fold set
        |> Process.stdinFrom (InputSource.Stream(FlowStream.fromDequeue questions))
        |> Process.maxLineLength settings.ReplyCharacters
        |> Process.maxOutputBytes None (Some settings.ErrorBytes)
        |> Process.onStarted (fun started ->
            Volatile.Write(&identifier, started.ProcessId)
            Flow.succeed ())
        |> Process.streamStdoutLines
        |> ProcessStream.runForEach (fun line -> if not (replies.TryAdd line) then finish Ended.UnaskedLine)
    let run () =
        let reason =
            match talking.RunSynchronously(ProcessHostEnvironment.live, stop.Token) with
            | Exit.Success _ -> Ended.Stopped "it ended"
            | Exit.Failure cause ->
                match Cause.failures cause with
                | ProcessError.StartFailed failure :: _ -> Ended.NotStarted failure.Message
                | (ProcessError.OutputTooLarge _ | ProcessError.LineTooLong _) :: _ -> Ended.TooMuchOutput
                | _ -> Ended.Stopped(string cause)
        finish reason
    let runner = Thread(run, IsBackground = true)
    do runner.Start()

    /// The memory a process uses now, or none if there is no such process.
    static member MemoryOf(identifier: int) =
        // .NET takes process 0, the number of a program that has not started yet, to mean this one.
        if identifier = 0 then
            0L
        else
            try
                use running = Process.GetProcessById identifier in running.WorkingSet64
            with
            | :? ArgumentException
            | :? InvalidOperationException -> 0L

    /// The next line it prints, which it may do without being asked when it has just started.
    member _.Hear(milliseconds: int) : Result<string, Ended> =
        let clock = Stopwatch.StartNew()
        let mutable reply = null
        while isNull reply && ended.IsNone do
            if replies.TryTake(&reply, 10) then
                ()
            elif clock.ElapsedMilliseconds >= int64 milliseconds then
                finish Ended.NoReplyInTime
            elif
                settings.MemoryBytes
                |> Option.exists (fun most -> Conversation.MemoryOf(Volatile.Read &identifier) > most)
            then
                finish Ended.TooMuchMemory
        // It may have answered just before it ended.
        if isNull reply && not (replies.TryTake &reply) then Error ended.Value else Ok reply

    member this.Ask(question: string, milliseconds: int) : Result<string, Ended> =
        match ended with
        | Some reason -> Error reason
        | None ->
            Queue.tryOffer (Encoding.UTF8.GetBytes(question + "\n")) questions |> ignore
            this.Hear milliseconds

    interface IDisposable with
        member _.Dispose() =
            finish (Ended.Stopped "it is no longer needed")
            runner.Join()
            replies.Dispose()
            stop.Dispose()
