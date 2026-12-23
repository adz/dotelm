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
    /// Looked at while waiting for a reply.
    MemoryBytes: int64 option
    ReplyCharacters: int
    ErrorBytes: int64
}

module private Memory =
    let usedBy (identifier: int) =
        try
            use running = Process.GetProcessById identifier in running.WorkingSet64
        with
        | :? ArgumentException
        | :? InvalidOperationException -> 0L

/// A program that stays running and answers each line it is given with one line.
/// Once it has ended, every question gives the reason.
type Conversation(settings: Conversing, ?memoryUsedBy: int -> int64) =
    let memoryOf = defaultArg memoryUsedBy Memory.usedBy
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
        let hidden = [ for name in Environment.GetEnvironmentVariables().Keys -> string name, None ]
        let given = [ for name, value in settings.Environment -> name, Some value ]
        let heard line =
            match Queue.tryOffer line replies with
            | QueueTryOfferResult.Accepted -> ()
            | _ -> finish Ended.UnaskedLine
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
    /// Fails when it uses more memory than it may, and never succeeds. One look proves nothing: for an instant after
    /// its start, Linux can report the memory of the program that started it.
    let watch most : Flow<unit, Ended, string> =
        let rec look before identifier = flow {
            let over = memoryOf identifier > most
            if before && over then
                return! Flow.fail Ended.TooMuchMemory
            else
                do! Flow.sleep (TimeSpan.FromMilliseconds 10.)
                return! look over identifier
        }
        Deferred.await started |> Flow.bind (look false)

    /// The next line it prints, which it may do without being asked when it has just started.
    member _.Hear(milliseconds: int) : Result<string, Ended> =
        let reply = Dequeue.take replies |> Flow.race reasonItEnded
        let watched =
            match settings.MemoryBytes with
            | Some most -> reply |> Flow.race (watch most)
            | None -> reply
        watched
        |> Flow.timeout (TimeSpan.FromMilliseconds(float milliseconds)) Ended.NoReplyInTime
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

    interface IDisposable with
        member _.Dispose() =
            finish (Ended.Stopped "it is no longer needed")
            running.StopAndWait(TimeSpan.FromSeconds 30.) |> ignore
