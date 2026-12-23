/// Replaces a user's file. The new text is written beside it and then takes its place, so the old file stays whole
/// when the disk is full, or the program is stopped halfway.
module DotElm.Cli.Replacing

open System
open System.IO
open Axial
open Axial.FileSystem
open DotElm.Cli.Host

/// The new file is another file than the old one, so who may use it has to be carried over.
let private keepingMode (path: string) (replace: Flow<Host, FileSystemError, unit>) =
    if OperatingSystem.IsWindows() || not (File.Exists path) then
        replace
    else
        let mode = File.GetUnixFileMode path
        replace |> Flow.map (fun () -> File.SetUnixFileMode(path, mode))

/// A link stays a link: the file that it names is replaced.
let private target path : Flow<Host, FileSystemError, string> = flow {
    let! there = FileSystem.fileExists path
    if there then
        let! named = FileSystem.resolveSymbolicLinkTarget true path
        return Option.defaultValue path named
    else
        return path
}

let text (path: string) (content: string) : Flow<Host, string, unit> =
    flow {
        let! path = target path
        do! Files.writeAtomic path (Text.Encoding.UTF8.GetBytes content) |> keepingMode path
    }
    |> Flow.mapError (fun problem -> $"{path} could not be written, and is as it was: {problem}")
