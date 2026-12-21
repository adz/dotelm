/// Runs another program to its end. Axial.Process reads both outputs while it writes the input, and stops the program
/// and everything it started if this one is stopped.
module DotElm.Programs.Tools

open Axial
open Axial.Process

[<RequireQualifiedAccess>]
type Problem =
    /// The program could not be started, most often because it is not there.
    | NotStarted of string
    /// It ended with another code than 0, having printed this as errors.
    | Refused of string
    | Interrupted of string

/// The bytes it printed.
let run program arguments folder (input: string) : Result<byte array, Problem> =
    let finished =
        Process.commandArgs program arguments
        |> Process.workingDirectory folder
        |> Process.stdinFromText input
        |> Process.captureStderrAll
        |> Process.tryRun
    match finished with
    | Exit.Success result -> Ok result.StdOutCapture.Bytes
    | Exit.Failure(Cause.Fail(ProcessError.StartFailed reason)) -> Error(Problem.NotStarted reason.Message)
    | Exit.Failure(Cause.Fail(ProcessError.StageFailed failure)) ->
        Error(Problem.Refused(failure.Stage.StdErrCapture.Text.Trim()))
    | Exit.Failure cause -> Error(Problem.Interrupted(string cause))
