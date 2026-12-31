/// Other programs. Axial.Process starts and stops them; this finds them by the same rule as in C.
namespace DotElm.ChildProcess

open System
open System.IO
open System.Runtime.InteropServices
open System.Text
open Axial
open Axial.FileSystem
open Axial.Process
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/child-process@1.0.0")>]
do ()

/// What starts programs, and the files that they are looked for in.
type Starter = {
    Process: IProcess
    FileSystem: IFileSystem
} with

    interface IHasProcess with
        member starter.Process = starter.Process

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

    let private onWindows (files: IFileSystem) (name: string) =
        let endings =
            (Environment.GetEnvironmentVariable "PATHEXT" |> Option.ofObj |> Option.defaultValue ".COM;.EXE;.BAT;.CMD")
                .Split(';', StringSplitOptions.RemoveEmptyEntries)
            |> List.ofArray
            |> List.filter (fun ending -> hasEnding ending (programs @ scripts))
        let candidates (start: string) = [
            if hasEnding start (programs @ scripts) then yield start
            for ending in endings do
                yield start + ending
        ]
        let isPath = name.IndexOfAny [| '/'; '\\'; ':' |] >= 0
        let found =
            if isPath then
                candidates (Path.GetFullPath name) |> List.tryFind files.FileExists
            else
                folders ()
                |> Seq.collect (fun folder -> candidates (Path.GetFullPath(Path.Combine(folder, name))))
                |> Seq.tryFind files.FileExists
        match found with
        | Some path when hasEnding path scripts -> Error $"{path} is a script. Name the program that it starts."
        | Some path -> Ok path
        | None when isPath -> Error "there is no such program"
        | None -> Error "there is no such program in the folders of PATH"

    [<DllImport("libc", EntryPoint = "access")>]
    extern int private access([<MarshalAs(UnmanagedType.LPUTF8Str)>] string path, int what)

    let private canRun (files: IFileSystem) (path: string) =
        let toRun = 1
        files.FileExists path && access (path, toRun) = 0

    let private onUnix (files: IFileSystem) (name: string) =
        if name.Contains '/' then
            let path = Path.GetFullPath name
            if canRun files path then Ok path
            elif files.FileExists path then Error "it may not be run"
            else Error "there is no such program"
        else
            folders ()
            |> Seq.map (fun folder -> Path.GetFullPath(Path.Combine(folder, name)))
            |> Seq.tryFind (canRun files)
            |> Option.map Ok
            |> Option.defaultValue (Error "there is no such program in the folders of PATH")

    let find files name = if OperatingSystem.IsWindows() then onWindows files name else onUnix files name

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
        services.With<Starter>({ Process = ProcessHostEnvironment.live.Process; FileSystem = FileSystem.live })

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

    static member private Limits(given: ElmList<int64>) =
        match given.ToArray() with
        | [| timeout; overall; keptOutput; keptErrors; mostOutput; mostErrors |] -> {
            Timeout = timeout
            Overall = overall
            KeptOutput = keptOutput
            KeptErrors = keptErrors
            MostOutput = mostOutput
            MostErrors = mostErrors
          }
        | others -> invalidArg (nameof given) $"{others.Length} limits in place of 6"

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

    /// The command, when there are such a program and such a folder.
    static member private Found(starter: Starter, words: ElmList<string>, place: Maybe<string>, changes) = flow {
        let words = words.ToArray() |> List.ofArray
        let! program =
            Lookup.find starter.FileSystem words.Head
            |> Flow.fromResult
            |> Flow.mapError (Failures.failure "StartFailed")
        match place with
        | :? Maybe<string>.Just as just when not (starter.FileSystem.DirectoryExists just.Item0) ->
            return! Flow.fail (Failures.failure "StartFailed" $"there is no folder {just.Item0}")
        | _ -> return Raw.Command(program, words.Tail, place, changes)
    }

    [<Elm("ChildProcess.Raw.run"); Needs(typeof<Starter>)>]
    static member Run
        (words: ElmList<string>, place: Maybe<string>, changes: ElmList<string>, input: Bytes, limits: ElmList<int64>)
        =
        let work = flow {
            let! starter = Flow.envWith (fun (world: World) -> world.Get<Starter>())
            let! found = Raw.Found(starter, words, place, changes)
            let command = found |> Process.stdinFromBytes (input.Memory.ToArray())
            let! result =
                Process.toFlow (Raw.Limited(Raw.Limits limits, command))
                |> Flow.localEnv (fun _ -> starter)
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

    [<Elm("ChildProcess.Raw.launch"); Needs(typeof<Starter>)>]
    static member Launch(words: ElmList<string>, place: Maybe<string>, changes: ElmList<string>) =
        let work = flow {
            let! starter = Flow.envWith (fun (world: World) -> world.Get<Starter>())
            let! command = Raw.Found(starter, words, place, changes)
            do! Process.launch command |> Flow.localEnv (fun _ -> starter) |> Flow.mapError Failures.ofAxial
            return Unit()
        }
        Task<ElmTuple<string, string>, _>(work)

    [<Elm("ChildProcess.Raw.thisProgram"); Needs(typeof<Starter>)>]
    static member ThisProgram() =
        let work =
            Flow.delay (fun () ->
                match Environment.ProcessPath |> Option.ofObj with
                | Some path -> Flow.succeed path
                | None -> Flow.fail (Failures.failure "IoFailed" "its path is not known"))
        Task<ElmTuple<string, string>, string>(work)

    /// The program runs in a scope of its own, so leaving that stops it.
    [<Elm("ChildProcess.Raw.whileRunning"); Needs(typeof<Starter>)>]
    static member WhileRunning
        (
            words: ElmList<string>,
            place: Maybe<string>,
            changes: ElmList<string>,
            outputFile: Maybe<string>,
            errorsFile: Maybe<string>,
            body: Task<ElmTuple<string, string>, 'Value>
        ) : Task<ElmTuple<string, string>, 'Value> =
        let into toFile discard (file: Maybe<string>) =
            match file with
            | :? Maybe<string>.Just as path -> toFile path.Item0
            | _ -> discard
        let work = flow {
            let! starter = Flow.envWith (fun (world: World) -> world.Get<Starter>())
            let! command = Raw.Found(starter, words, place, changes)
            let! started = Deferred.make ()
            let running =
                command
                |> into Process.stdoutToFile Process.stdoutToDiscard outputFile
                |> into Process.stderrToFile Process.stderrToDiscard errorsFile
                |> Process.withoutTimeout
                |> Process.onStarted (fun _ -> Deferred.succeed (Ok()) started |> Flow.ignore)
                |> Process.toFlow
                |> Flow.localEnv (fun _ -> starter)
                |> Flow.foldFlow (fun _ -> Flow.succeed ()) (fun error ->
                    // It says nothing any more once the program has started.
                    Deferred.succeed (Error(Failures.ofAxial error)) started |> Flow.ignore)
            let! _ = Flow.fork running
            match! Deferred.await started with
            | Ok() -> return! body.Flow
            | Error problem -> return! Flow.fail problem
        }
        Task<_, _>(Flow.scoped work)

    [<Elm("ChildProcess.Raw.textOf")>]
    static member TextOf(bytes: Bytes) : string = Encoding.UTF8.GetString bytes.Memory.Span
