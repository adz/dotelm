/// The world outside that a command may use. Everything that reads or changes it is a flow that asks for this, so a
/// test can give it a pretend one, and a problem comes back as a value.
module DotElm.Cli.Host

open System
open System.Collections
open Axial
open Axial.Console
open Axial.FileSystem
open Axial.Network
open Axial.Process
open DotElm.Programs

type Host = {
    FileSystem: IFileSystem
    Process: IProcess
    Console: IConsole
    Network: INetwork
} with

    interface IHasFileSystem with
        member host.FileSystem = host.FileSystem

    interface IHasProcess with
        member host.Process = host.Process

    interface IHasConsole with
        member host.Console = host.Console

    interface IHasNetwork with
        member host.Network = host.Network

let live = {
    FileSystem = FileSystem.live
    Process = Process.live FileSystem.live Console.live
    Console = Console.live
    Network = Network.live
}

/// Reads the process environment once: as its typed surroundings, and as the raw pairs that a restart needs.
let readSurroundings () : Surroundings * (string * string) list =
    let variables = [
        for item in Environment.GetEnvironmentVariables() |> Seq.cast<DictionaryEntry> ->
            string item.Key, string item.Value
    ]
    Surroundings.ofPairs variables, variables

/// Does the work in the real world. Only the code that answers a command calls this.
let run (work: Flow<Host, 'problem, 'value>) : Result<'value, 'problem> =
    match work |> Flow.run live with
    | Exit.Success value -> Ok value
    | Exit.Failure(Cause.Fail problem) -> Error problem
    | Exit.Failure cause -> failwith (Cause.prettyPrint (fun _ -> "") cause)

/// The same, for work that cannot fail.
let get (work: Flow<Host, Never, 'value>) : 'value = run work |> Result.defaultWith Never.absurd

/// The work cannot go on, for this reason, which the tool says at its end. Only for where no caller could do better.
exception GivenUp of reason: string with
    override this.Message = this.reason

/// The project as a whole is wrong for what was asked, for this reason, as when its `main` is nothing that runs.
exception Mistaken of reason: string with
    override this.Message = this.reason
