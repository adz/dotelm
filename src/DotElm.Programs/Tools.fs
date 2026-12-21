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

let private printed (finished: Exit<ProcessResult, ProcessError>) =
    match finished with
    | Exit.Success result -> Ok result.StdOutCapture.Bytes
    | Exit.Failure(Cause.Fail(ProcessError.StartFailed reason)) -> Error(Problem.NotStarted reason.Message)
    | Exit.Failure(Cause.Fail(ProcessError.StageFailed failure)) ->
        Error(Problem.Refused(failure.Stage.StdErrCapture.Text.Trim()))
    | Exit.Failure cause -> Error(Problem.Interrupted(string cause))

/// The bytes it printed.
let run program arguments folder (input: string) : Result<byte array, Problem> =
    Process.commandArgs program arguments
    |> Process.workingDirectory folder
    |> Process.stdinFromText input
    |> Process.captureStderrAll
    |> Process.tryRun
    |> printed

/// The bytes it printed, or `None` if it was stopped for still running at the end of its time. The time includes
/// giving it the input and reading what it prints.
let runWithin (milliseconds: int) program arguments (input: string) : Result<byte array, Problem> option =
    Process.commandArgs program arguments
    |> Process.stdinFromText input
    |> Process.captureStderrAll
    |> Process.overallTimeout (TimeSpan.FromMilliseconds(float (max 1 milliseconds)))
    |> Process.tryRun
    |> function
        | Exit.Failure(Cause.Fail(ProcessError.OverallTimedOut _)) -> None
        | finished -> Some(printed finished)
