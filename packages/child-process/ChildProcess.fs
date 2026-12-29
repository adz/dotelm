/// Other programs. Axial.Process starts and stops them; this finds them by the same rule as in C.
namespace DotElm.ChildProcess

open System
open System.IO
open System.Text
open Axial
open Axial.Process
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/child-process@1.0.0")>]
do ()

/// Where a program is. .NET also looks in the working folder, which anyone may have written to.
module private Lookup =
    let private folders () =
        (Environment.GetEnvironmentVariable "PATH" |> Option.ofObj |> Option.defaultValue "").Split Path.PathSeparator
        |> Seq.map _.Trim('"')
        |> Seq.filter (fun folder -> folder <> "")

    let private hasEnding (path: string) (endings: string list) =
        endings |> List.exists (fun ending -> path.EndsWith(ending, StringComparison.OrdinalIgnoreCase))

    let private scripts = [ ".cmd"; ".bat" ]
    let private programs = [ ".exe"; ".com" ]

    let private onWindows (name: string) =
        let endings =
            (Environment.GetEnvironmentVariable "PATHEXT" |> Option.ofObj |> Option.defaultValue ".COM;.EXE;.BAT;.CMD")
                .Split(';', StringSplitOptions.RemoveEmptyEntries)
            |> List.ofArray
            |> List.filter (fun ending -> hasEnding ending (programs @ scripts))
        let candidates (start: string) = [
            if hasEnding start (programs @ scripts) then
                yield start
            for ending in endings do
                yield start + ending
        ]
        let isPath = name.IndexOfAny [| '/'; '\\'; ':' |] >= 0
        let found =
            if isPath then
                candidates (Path.GetFullPath name) |> List.tryFind File.Exists
            else
                folders ()
                |> Seq.collect (fun folder -> candidates (Path.GetFullPath(Path.Combine(folder, name))))
                |> Seq.tryFind File.Exists
        match found with
        | Some path when hasEnding path scripts -> Error $"{path} is a script. Name the program that it starts."
        | Some path -> Ok path
        | None when isPath -> Error "there is no such program"
        | None -> Error "there is no such program in the folders of PATH"

    let private canRun (path: string) =
        let anyone = UnixFileMode.UserExecute ||| UnixFileMode.GroupExecute ||| UnixFileMode.OtherExecute
        File.Exists path && File.GetUnixFileMode path &&& anyone <> UnixFileMode.None

    let private onUnix (name: string) =
        if name.Contains '/' then
            let path = Path.GetFullPath name
            if canRun path then Ok path
            elif File.Exists path then Error "it may not be run"
            else Error "there is no such program"
        else
            folders ()
            |> Seq.map (fun folder -> Path.GetFullPath(Path.Combine(folder, name)))
            |> Seq.tryFind canRun
            |> Option.map Ok
            |> Option.defaultValue (Error "there is no such program in the folders of PATH")

    let find name = if OperatingSystem.IsWindows() then onWindows name else onUnix name

module private Failures =
    let failure (kind: string) (reason: string) = ElmTuple<string, string>(kind, reason)

    let ofAxial error =
        match error with
        | ProcessError.StartFailed found -> failure "StartFailed" found.Message
        | ProcessError.StageTimedOut _ -> failure "TimedOut" ""
        | ProcessError.OverallTimedOut _ -> failure "OverallTimedOut" ""
        | ProcessError.OutputTooLarge found ->
            failure "OutputTooLarge" (if found.Channel = OutputChannel.StdOut then "stdout" else "stderr")
        | other -> failure "IoFailed" (other.ToString())

/// The limits in the order of `ChildProcess.Raw.run`.
type private Limits = {
    Timeout: int64
    Overall: int64
    KeptOutput: int64
    KeptErrors: int64
    MostOutput: int64
    MostErrors: int64
}

/// What the module `ChildProcess.Raw` does.
[<AbstractClass; Sealed>]
type Raw =
    [<AddsServices>]
    static member Services(services: Services) =
        services.With<IProcess>(ProcessHostEnvironment.live.Process)

    static member private Command(program: string, arguments, folder: Maybe<string>, variables: ElmList<string>) =
        let start = Process.commandArgs program arguments
        let inFolder =
            match folder with
            | :? Maybe<string>.Just as just -> Process.workingDirectory (Path.GetFullPath just.Item0) start
            | _ -> start
        (inFolder, variables.ToArray())
        ||> Array.fold (fun command variable ->
            match variable.IndexOf '=' with
            | -1 -> Process.removeEnvironment variable command
            | split -> Process.environment variable[.. split - 1] variable[split + 1 ..] command)

    static member private Limited(limits: Limits, command) =
        let time (milliseconds: int64) = TimeSpan.FromMilliseconds(float (min milliseconds 1_000_000_000L))
        let size (count: int64) = int (min count (int64 Int32.MaxValue))
        let when' limit change specification = if limit < 0L then specification else change limit specification
        let most limit = if limit < 0L then None else Some limit
        command
        |> when' limits.Timeout (time >> Process.timeout)
        |> Process.ofCommand
        |> when' limits.Overall (fun limit -> Process.overallTimeout (time limit))
        |> Process.maxOutputBytes (most limits.MostOutput) (most limits.MostErrors)
        |> (if limits.KeptOutput < 0L then Process.captureAll else Process.captureTail (size limits.KeptOutput))
        |> (if limits.KeptErrors < 0L then
                Process.captureStderrAll
            else
                Process.captureStderrTail (size limits.KeptErrors))

    static member private Captured(captured: CapturedOutput) =
        ElmTuple<Bytes, bool>(Bytes(ReadOnlyMemory captured.Bytes), captured.Truncated)

    [<Elm("ChildProcess.Raw.run"); Needs(typeof<IProcess>)>]
    static member Run
        (
            words: ElmList<string>,
            folder: Maybe<string>,
            variables: ElmList<string>,
            input: Bytes,
            limits: ElmList<int64>
        ) =
        let work = flow {
            let! processes = Flow.envWith (fun (world: World) -> world.Get<IProcess>())
            let words = words.ToArray() |> List.ofArray
            let! program = Lookup.find words.Head |> Flow.fromResult |> Flow.mapError (Failures.failure "StartFailed")
            match folder with
            | :? Maybe<string>.Just as just when not (Directory.Exists just.Item0) ->
                return! Flow.fail (Failures.failure "StartFailed" $"there is no folder {just.Item0}")
            | _ -> ()
            let limits =
                match limits.ToArray() with
                | [| timeout; overall; keptOutput; keptErrors; mostOutput; mostErrors |] -> {
                    Timeout = timeout
                    Overall = overall
                    KeptOutput = keptOutput
                    KeptErrors = keptErrors
                    MostOutput = mostOutput
                    MostErrors = mostErrors
                  }
                | others -> invalidOp $"{others.Length} limits in place of 6"
            let command =
                Raw.Command(program, words.Tail, folder, variables)
                |> Process.stdinFromBytes (input.Memory.ToArray())
            let! result =
                Process.toFlow (Raw.Limited(limits, command))
                |> Flow.localEnv (fun _ -> { new IHasProcess with member _.Process = processes })
                // Which codes are a success is decided in Elm.
                |> Flow.foldFlow Flow.succeed (function
                    | ProcessError.StageFailed found -> Flow.succeed found.Result
                    | error -> Flow.fail (Failures.ofAxial error))
            return
                ElmTuple<int64, ElmTuple<Bytes, bool>, ElmTuple<Bytes, bool>>(
                    int64 result.ExitCode,
                    Raw.Captured result.StdOutCapture,
                    Raw.Captured result.StdErrCapture
                )
        }
        Task<ElmTuple<string, string>, _>(work)

    [<Elm("ChildProcess.Raw.textOf")>]
    static member TextOf(bytes: Bytes) : string = Encoding.UTF8.GetString bytes.Memory.Span
