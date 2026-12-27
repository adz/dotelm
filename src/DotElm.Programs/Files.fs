/// Files for the parts of the compiler that are no flows themselves.
module DotElm.Programs.Files

open System.IO
open Axial
open Axial.FileSystem

/// What work with files asks for.
type Disk = {
    FileSystem: IFileSystem
} with

    interface IHasFileSystem with
        member disk.FileSystem = disk.FileSystem

/// Does the work on this computer's disk. A problem is thrown, for a caller that cannot go on without the file.
let now (work: Flow<Disk, FileSystemError, 'value>) : 'value =
    match work |> Flow.run { FileSystem = FileSystem.live } with
    | Exit.Success value -> value
    | Exit.Failure(Cause.Fail problem) -> raise (IOException(string problem))
    | Exit.Failure cause -> failwith (Cause.prettyPrint string cause)

let exists path = now (FileSystem.fileExists path)

/// A new folder for temporary files. Whoever asks for it deletes it.
let newFolder (prefix: string) : Flow<#IHasFileSystem, FileSystemError, string> = flow {
    let! files = FileSystem.service
    return!
        Flow.attemptBlocking (fun _ -> files.CreateTemporaryDirectory prefix)
        |> Flow.mapError (FileSystemError.fromException None)
}
