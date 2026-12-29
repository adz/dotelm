/// Finds an application's sources and the libraries that come with this tool.
module DotElm.Cli.Project

open System
open System.IO
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Cli.Sources

let package = "app"

/// The libraries beside the program, unless others are asked for.
let libraries = Path.Combine(AppContext.BaseDirectory, "libraries")

/// A file as it was last read.
type private Known = { Size: int64; Written: DateTimeOffset; Source: SourceFile }

/// Whether a file below a folder was put there by a tool. .NET builds a project's tests into `bin`, with a copy of
/// dotelm and its libraries. None of these names can be a part of a module's name.
let isMade (folder: string) (path: string) =
    Path.GetRelativePath(folder, path).Split Path.DirectorySeparatorChar
    |> Array.exists (fun part -> List.contains part [ "bin"; "obj"; "elm-stuff"; "node_modules" ])

/// How many times in a row a file may be missing or locked, as while an editor replaces it, before that is a problem.
[<Literal>]
let private Patience = 5

/// Reads the Elm files under some folders of a project, and again only those whose size or time has changed.
type Reader(root: string, parts: string list) =
    let mutable known: Map<string, Known> = Map.empty
    let mutable failed = 0

    let read part folder (file: FileSystemEntry) : Flow<Host, FileSystemError, Known> = flow {
        match Map.tryFind file.FullPath known with
        | Some before when before.Size = file.Size && before.Written = file.LastWriteTimeUtc -> return before
        | _ ->
            let! text = FileSystem.readAllText file.FullPath
            let relative = Path.GetRelativePath(folder, file.FullPath).Replace('\\', '/')
            return {
                Size = file.Size
                Written = file.LastWriteTimeUtc
                Source = {
                    Id = {
                        Package = package
                        Name = relative.Substring(0, relative.Length - 4).Split '/' |> List.ofArray
                    }
                    Path = part + "/" + relative
                    Text = text
                }
            }
    }

    let readPart part : Flow<Host, FileSystemError, Known list> = flow {
        let folder = Path.GetFullPath(Path.Combine(root, part))
        let! there = FileSystem.directoryExists folder
        if there then
            let! files = FileSystem.enumerateFileSystemInfos folder "*.elm" SearchOption.AllDirectories
            return!
                files
                |> Seq.filter (fun file -> file.Kind = FileSystemEntryKind.File && not (isMade folder file.FullPath))
                |> Seq.sortWith (fun first second -> String.CompareOrdinal(first.FullPath, second.FullPath))
                |> Flow.traverse (fun file -> read part folder file |> Flow.map (fun found -> file.FullPath, found))
                |> Flow.map (fun found ->
                    known <- (known, found) ||> List.fold (fun known (path, file) -> known.Add(path, file))
                    List.map snd found)
        else
            return []
    }

    member _.Read() : Flow<Host, FileSystemError, SourceFile list> = flow {
        let! files = parts |> Flow.traverse readPart |> Flow.map List.concat
        let! now = Clock.now
        // A file can change twice within one tick of the disk's clock, so one written just now is read again next time.
        let settled = now - TimeSpan.FromSeconds 2.
        known <- known |> Map.filter (fun _ file -> file.Written <= settled)
        return files |> List.map _.Source
    }

    /// The same for someone who asks again and again: nothing while an editor is replacing a file. A problem that stays
    /// is told once.
    member this.Poll(say: string -> unit) : Flow<Host, Never, SourceFile list option> =
        this.Read()
        |> Flow.map (fun sources ->
            // Saving often empties a file first and writes it then.
            let isBeingSaved = sources |> List.exists (fun source -> source.Text = "")
            failed <- if isBeingSaved then failed + 1 else 0
            if isBeingSaved && failed < Patience then None else Some sources)
        |> Flow.recover (fun problem ->
            failed <- failed + 1
            if failed = Patience then say (string problem + "\n")
            Flow.succeed None)

/// The whole path of a source, for a debugger. The packages that come with the tool have no file, and keep their short one.
let place root (path: string) : Flow<Host, FileSystemError, string> = flow {
    let own = Path.Combine(root, path)
    let! isOwn = FileSystem.fileExists own
    let! isWhole = FileSystem.fileExists path
    return
        if isOwn then Path.GetFullPath own
        elif isWhole then Path.GetFullPath path
        else path
}

[<RequireQualifiedAccess; Struct>]
type Part =
    | Program
    /// With its properties and tests.
    | Everything

/// Where they are, which is not a part of their modules' names.
let foldersOf part =
    match part with
    | Part.Program -> [ "src" ]
    | Part.Everything -> [ "src"; "checks"; "tests" ]

let sourcesReader root = Reader(root, foldersOf Part.Program)
let checksReader root = Reader(root, foldersOf Part.Everything)

/// Every Elm file under the project's `src`, named by where it is.
let sources root = (sourcesReader root).Read()

/// And those of its properties and tests.
let checks root = (checksReader root).Read()
