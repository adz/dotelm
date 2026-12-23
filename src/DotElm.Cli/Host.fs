/// The world outside that a command may use. Everything that reads or changes it is a flow that asks for this, so a
/// test can give it a pretend one, and a problem comes back as a value.
module DotElm.Cli.Host

open System.Threading
open Axial
open Axial.Console
open Axial.FileSystem
open Axial.Process

type Host = {
    FileSystem: IFileSystem
    Process: IProcess
    Console: IConsole
} with

    interface IHasFileSystem with
        member host.FileSystem = host.FileSystem

    interface IHasProcess with
        member host.Process = host.Process

    interface IHasConsole with
        member host.Console = host.Console

let live = { FileSystem = FileSystem.live; Process = Process.live FileSystem.live Console.live; Console = Console.live }

/// Does the work in the real world. Only the code that answers a command calls this.
let run (work: Flow<Host, 'problem, 'value>) : Result<'value, 'problem> =
    match work.RunSynchronously(live, CancellationToken.None) with
    | Exit.Success value -> Ok value
    | Exit.Failure(Cause.Fail problem) -> Error problem
    | Exit.Failure cause -> failwith (Cause.prettyPrint (fun _ -> "") cause)

/// The same, for work that cannot fail.
let get (work: Flow<Host, Never, 'value>) : 'value = run work |> Result.defaultWith Never.absurd
