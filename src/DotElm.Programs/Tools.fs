/// Runs another program to its end. Axial.Process reads both outputs while it writes the input, and stops the program
/// and everything it started if this one is stopped.
module DotElm.Programs.Tools

open System
open Axial
open Axial.Process

[<RequireQualifiedAccess>]
type Problem =
    /// The program could not be started, most often because it is not there.
    | NotStarted of string
    /// It ended with another code than 0, having printed this as errors.
    | Refused of string
    | Interrupted of string

let internal problem error =
    match error with
    | ProcessError.StartFailed reason -> Problem.NotStarted reason.Message
    | ProcessError.StageFailed failure -> Problem.Refused(failure.Stage.StdErrCapture.Text.Trim())
    | other -> Problem.Interrupted(string other)

/// The bytes it printed.
let run<'env when 'env :> IHasProcess> program arguments folder (input: string) : Flow<'env, Problem, byte array> =
    Process.commandArgs program arguments
    |> Process.workingDirectory folder
    |> Process.stdinFromText input
    |> Process.captureStderrAll
    |> DSL.toFlow
    |> Flow.map _.StdOutCapture.Bytes
    |> Flow.mapError problem

/// Like `runWithin`, for a program that may end with other codes too.
let runAccepting codes (milliseconds: int) program arguments (input: string) : Result<byte array, Problem> option =
    Process.commandArgs program arguments
    |> Process.successCodes codes
    |> Process.stdinFromText input
    |> Process.captureStderrAll
    |> Process.overallTimeout (TimeSpan.FromMilliseconds(float (max 1 milliseconds)))
    |> Process.tryRun
    |> function
        | Exit.Failure(Cause.Fail(ProcessError.OverallTimedOut _)) -> None
        | Exit.Success result -> Some(Ok result.StdOutCapture.Bytes)
        | Exit.Failure(Cause.Fail error) -> Some(Error(problem error))
        | Exit.Failure cause -> Some(Error(Problem.Interrupted(string cause)))

/// The bytes it printed, or `None` if it was stopped for still running at the end of its time. The time includes
/// giving it the input and reading what it prints.
let runWithin (milliseconds: int) program arguments (input: string) : Result<byte array, Problem> option =
    runAccepting [ 0 ] milliseconds program arguments input
