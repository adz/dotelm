/// Replaces a user's file. The new text is written beside it and then takes its place, so the old file stays whole
/// when the disk is full, or the program is stopped halfway.
module DotElm.Cli.Replacing

open System
open System.IO
open System.Threading
open Axial
open Axial.FileSystem

type private Disk = {
    FileSystem: IFileSystem
} with

    interface IHasFileSystem with
        member disk.FileSystem = disk.FileSystem

/// The new file is another file than the old one, so who may use it has to be carried over.
let private keepingMode (path: string) (replace: Flow<Disk, FileSystemError, unit>) =
    if OperatingSystem.IsWindows() || not (File.Exists path) then
        replace
    else
        let mode = File.GetUnixFileMode path
        replace |> Flow.map (fun () -> File.SetUnixFileMode(path, mode))

/// A link stays a link: the file that it names is replaced.
let private target path : Flow<Disk, FileSystemError, string> = flow {
    let! there = FileSystem.fileExists path
    if there then
        let! named = FileSystem.resolveSymbolicLinkTarget true path
        return Option.defaultValue path named
    else
        return path
}

let bytes (path: string) (content: byte array) : Result<unit, string> =
    flow {
        let! path = target path
        do! Files.writeAtomic path content |> keepingMode path
    }
    |> fun work -> work.RunSynchronously({ FileSystem = FileSystem.live }, CancellationToken.None)
    |> function
        | Exit.Success() -> Ok()
        | Exit.Failure(Cause.Fail problem) -> Error $"{path} could not be written, and is as it was: {problem}"
        | Exit.Failure cause -> Error $"{path} could not be written, and is as it was: {Cause.prettyPrint string cause}"

let text (path: string) (content: string) = bytes path (Text.Encoding.UTF8.GetBytes content)
