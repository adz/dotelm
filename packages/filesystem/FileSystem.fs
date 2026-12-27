/// Files with text, for every program. What is written is on the disk when the task is done, and nothing is left half
/// written.
namespace DotElm.Files

open System
open System.IO
open System.Text
open Axial
open Axial.FileSystem
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/filesystem@1.0.0")>]
do ()

/// The files of this computer. One task at a time uses them, so none reads what another is still writing.
type Disk = {
    FileSystem: IFileSystem
    Turn: FlowSemaphore
} with

    interface IHasFileSystem with
        member disk.FileSystem = disk.FileSystem

module private Lines =
    let private lineBreak = byte '\n'

    /// Where the last finished line ends.
    let finished (stream: Stream) =
        let part = Array.zeroCreate<byte> 4096
        let rec before (position: int64) =
            let start = max 0L (position - int64 part.Length)
            let count = int (position - start)
            if count = 0 then
                0L
            else
                stream.Position <- start
                stream.ReadExactly(part, 0, count)
                match Array.LastIndexOf(part, lineBreak, count - 1, count) with
                | -1 -> before start
                | found -> start + int64 found + 1L
        before stream.Length

    let append (fileSystem: IFileSystem) path (line: byte array) =
        use stream = fileSystem.OpenFile(path, FileMode.OpenOrCreate, FileAccess.ReadWrite, FileShare.Read)
        let finished = finished stream
        if finished < stream.Length then stream.SetLength finished
        stream.Position <- finished
        stream.Write(ReadOnlySpan [| yield! line; lineBreak |])
        // Not only out of this program: also out of the memory of the computer.
        stream.Flush true

/// What the module `FileSystem` does.
[<AbstractClass; Sealed>]
type FileSystem =
    [<AddsServices>]
    static member Services(services: Services) =
        match Semaphore.make 1 |> Flow.run () with
        | Exit.Success turn -> services.With<Disk>({ FileSystem = Axial.FileSystem.FileSystem.live; Turn = turn })
        | Exit.Failure cause -> invalidOp $"No semaphore: {cause}"

    /// Text that isn't text is a failure, and never quietly becomes other text.
    static member private Utf8 = UTF8Encoding(false, true)

    static member private Bytes(text: string) =
        try
            Ok(FileSystem.Utf8.GetBytes text)
        with :? EncoderFallbackException ->
            Error "it has half a character in it, which can't be written"

    static member private Text(bytes: byte array) =
        let mark = Encoding.UTF8.Preamble
        let start = if bytes.AsSpan().StartsWith mark then mark.Length else 0
        try
            Ok(FileSystem.Utf8.GetString(bytes, start, bytes.Length - start))
        with :? DecoderFallbackException ->
            Error "it is not UTF-8 text"

    static member private Work(what: string, path: string, work: Flow<Disk, string, 'A>) : Task<string, 'A> =
        Task<_, _>(
            Flow.envWith (fun (world: World) -> world.Get<Disk>())
            |> Flow.bind (fun disk ->
                work
                |> Semaphore.withPermit disk.Turn
                |> Flow.mapError (fun reason -> $"{what} {path}: {reason}")
                |> Flow.localEnv (fun _ -> disk))
        )

    static member private Blocking(work: IFileSystem -> 'A) : Flow<Disk, string, 'A> =
        Flow.envWith _.FileSystem
        |> Flow.bind (fun fileSystem -> Flow.attemptBlocking (fun _ -> work fileSystem) |> Flow.mapError _.Message)

    /// The folder of a file that is to be written.
    static member private Folder(path: string) =
        FileSystem.Blocking(fun fileSystem ->
            match Path.GetDirectoryName(fileSystem.GetFullPath path) with
            | null
            | "" -> ()
            | folder -> fileSystem.CreateDirectory folder)

    /// Nothing when there is no such file.
    static member private Existing(path: string) =
        FileSystem.Blocking(fun fileSystem ->
            try
                Some(fileSystem.ReadAllBytes path)
            with
            | :? FileNotFoundException
            | :? DirectoryNotFoundException -> None)

    [<Elm("FileSystem.appendLine"); Needs(typeof<Disk>)>]
    static member AppendLine(path: string, line: string) =
        let work = flow {
            if line.Contains '\n' then return! Flow.fail "a line can't have a line break in it"
            let! bytes = FileSystem.Bytes line |> Flow.fromResult
            do! FileSystem.Folder path
            do! FileSystem.Blocking(fun fileSystem -> Lines.append fileSystem path bytes)
            return Unit()
        }
        FileSystem.Work("adding a line to", path, work)

    [<Elm("FileSystem.readLines"); Needs(typeof<Disk>)>]
    static member ReadLines(path: string) =
        let work = flow {
            match! FileSystem.Existing path with
            | None -> return ElmList<string>.Of [||]
            | Some bytes ->
                // The unfinished line goes first: it may end in the middle of a character.
                let finished = Array.LastIndexOf(bytes, byte '\n') + 1
                let! text = FileSystem.Text bytes[.. finished - 1] |> Flow.fromResult
                let parts = text.Split '\n'
                return ElmList<string>.Of parts[.. parts.Length - 2]
        }
        FileSystem.Work("reading", path, work)

    [<Elm("FileSystem.read"); Needs(typeof<Disk>)>]
    static member Read(path: string) =
        let work = flow {
            match! FileSystem.Existing path with
            | None -> return (Maybe<string>.Nothing.Value :> Maybe<string>)
            | Some bytes ->
                let! text = FileSystem.Text bytes |> Flow.fromResult
                return (Maybe<string>.Just text :> Maybe<string>)
        }
        FileSystem.Work("reading", path, work)

    [<Elm("FileSystem.write"); Needs(typeof<Disk>)>]
    static member Write(path: string, text: string) =
        let work = flow {
            let! bytes = FileSystem.Bytes text |> Flow.fromResult
            do! FileSystem.Folder path
            do! Files.writeAtomic path bytes |> Flow.mapError string
            return Unit()
        }
        FileSystem.Work("writing", path, work)

    [<Elm("FileSystem.delete"); Needs(typeof<Disk>)>]
    static member Delete(path: string) =
        let work =
            FileSystem.Blocking(fun fileSystem ->
                if fileSystem.FileExists path then fileSystem.DeleteFile path
                Unit())
        FileSystem.Work("deleting", path, work)

    [<Elm("FileSystem.names"); Needs(typeof<Disk>)>]
    static member Names(folder: string) =
        let work =
            FileSystem.Blocking(fun fileSystem ->
                if fileSystem.DirectoryExists folder then
                    let names =
                        fileSystem.GetFiles(folder, "*", SearchOption.TopDirectoryOnly)
                        |> Array.map Path.GetFileName
                        |> Array.filter (fun name -> not (name.StartsWith '.'))
                        |> Array.sortWith (fun one other -> String.CompareOrdinal(one, other))
                    ElmList<string>.Of names
                else
                    ElmList<string>.Of [||])
        FileSystem.Work("listing", folder, work)
