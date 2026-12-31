/// Files for every program. A line, and a text that replaces a file, are on the disk when the task is done and never
/// half written. `writeAllBytes`, `moveFile` and `createDirectory` only do what the system does.
namespace DotElm.Files

open System
open System.IO
open System.Runtime.InteropServices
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
    IsSimulated: bool
    TryLock: string -> IDisposable option
    /// Puts the names in a folder on the disk. Flushing a file does not do that for a new name or a removal.
    FlushFolder: string -> unit
} with

    interface IHasFileSystem with
        member disk.FileSystem = disk.FileSystem

module private Folders =
    [<DllImport("libc", EntryPoint = "open", SetLastError = true)>]
    extern int private openFolder([<MarshalAs(UnmanagedType.LPUTF8Str)>] string path, int flags)
    [<DllImport("libc", EntryPoint = "fsync", SetLastError = true)>]
    extern int private flush(int handle)
    [<DllImport("libc", EntryPoint = "close")>]
    extern int private close(int handle)

    /// .NET opens no folder, so this asks the system itself. Windows keeps its names in a journal of its own.
    let flushed (path: string) =
        if not (OperatingSystem.IsWindows()) then
            let failed () =
                raise (
                    IOException
                        $"The folder {path} could not be put on the disk: {Marshal.GetLastPInvokeErrorMessage()}"
                )
            let folder = openFolder (path, 0)
            if folder < 0 then failed ()
            try
                if flush folder <> 0 then failed ()
            finally
                close folder |> ignore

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

module private Locks =
    let private busy (problem: IOException) =
        // FileStream reports a sharing violation HRESULT on Windows and EAGAIN on Linux.
        if OperatingSystem.IsWindows() then problem.HResult &&& 0xFFFF = 32 else problem.HResult = 11

    let tryOpen path =
        try
            Some(new FileStream(path, FileMode.OpenOrCreate, FileAccess.ReadWrite, FileShare.None) :> IDisposable)
        with :? IOException as problem when busy problem ->
            None

module private Failures =
    /// A failure as Elm gets it: the name of a case of `FileSystem.Error`, and the reason.
    let failure (kind: string) (reason: string) = ElmTuple<string, string>(kind, reason)

    let ofSystem error =
        match error with
        | FileSystemError.FileNotFound path -> failure "FileNotFound" path
        | FileSystemError.DirectoryNotFound path -> failure "DirectoryNotFound" path
        | FileSystemError.Unauthorized(_, reason) -> failure "Unauthorized" reason
        | FileSystemError.InvalidPath(_, reason) -> failure "InvalidPath" reason
        | FileSystemError.PathTooLong(_, reason) -> failure "PathTooLong" reason
        | FileSystemError.AlreadyExists path -> failure "Io" $"{path} is there already"
        | FileSystemError.Io(_, reason)
        | FileSystemError.Unsupported(_, reason)
        | FileSystemError.Unexpected(_, reason) -> failure "Io" reason

/// What the modules `FileSystem` and `Files` ask of the system.
[<AbstractClass; Sealed>]
type FileSystem =
    [<AddsServices>]
    static member Services(services: Services) =
        FileSystem.On(services, Axial.FileSystem.FileSystem.live, false, Folders.flushed, Locks.tryOpen)

    [<AddsSimulatedServices>]
    static member Simulated(services: Services) = FileSystem.Services(services, SimulatedDisk(services.Get<Power>()))

    /// For a run that a seed decides: the disk is the given one.
    static member Services(services: Services, disk: SimulatedDisk) =
        disk.Now <- fun () -> DateTime.UnixEpoch.AddMilliseconds (services.Get<IClock>()).Now
        FileSystem.On(services, disk.FileSystem, true, disk.FlushFolder, disk.TryLock)

    static member private On(services: Services, fileSystem, isSimulated, flushFolder, tryLock) =
        match Semaphore.make 1 |> Flow.run () with
        | Exit.Success turn ->
            let disk = {
                FileSystem = fileSystem
                Turn = turn
                IsSimulated = isSimulated
                FlushFolder = flushFolder
                TryLock = tryLock
            }
            // Libraries that call Axial themselves find the same disk under Axial's own name.
            services.With<Disk>(disk).With<IHasFileSystem>(disk)
        | Exit.Failure cause -> invalidOp $"No semaphore: {cause}"

    /// Text that isn't text is a failure, and never quietly becomes other text.
    static member private Utf8 = UTF8Encoding(false, true)

    static member private Bytes(text: string) =
        try
            Ok(FileSystem.Utf8.GetBytes text)
        with :? EncoderFallbackException ->
            Error(Failures.failure "Io" "it has half a character in it, which can't be written")

    static member private Text(bytes: byte array) =
        let mark = Encoding.UTF8.Preamble
        let start = if bytes.AsSpan().StartsWith mark then mark.Length else 0
        try
            Ok(FileSystem.Utf8.GetString(bytes, start, bytes.Length - start))
        with :? DecoderFallbackException ->
            Error(Failures.failure "Io" "it is not UTF-8 text")

    static member private Work(work: Flow<Disk, ElmTuple<string, string>, 'A>) : Task<ElmTuple<string, string>, 'A> =
        Task<_, _>(
            Flow.envWith (fun (world: World) -> world.Get<Disk>())
            |> Flow.bind (fun disk ->
                let work = work |> Flow.localEnv (fun (_: World) -> disk)
                // On other threads, as all work with files.
                (if disk.IsSimulated then Flows.Simulated work else work) |> Semaphore.withPermit disk.Turn)
        )

    static member private Blocking(work: IFileSystem -> 'A) : Flow<Disk, ElmTuple<string, string>, 'A> =
        Flow.envWith _.FileSystem
        |> Flow.bind (fun fileSystem ->
            Flow.attemptBlocking (fun _ -> work fileSystem)
            |> Flow.mapError (FileSystemError.fromException None >> Failures.ofSystem))

    /// The folder of a file that is to be written.
    static member private Folder(path: string) =
        FileSystem.Blocking(fun fileSystem ->
            match Path.GetDirectoryName(fileSystem.GetFullPath path) with
            | null
            | "" -> ()
            | folder ->
                // A file where a folder should be is another error on each system.
                let rec isBelowFile path =
                    not (String.IsNullOrEmpty path)
                    && (fileSystem.FileExists path || isBelowFile (Path.GetDirectoryName path))
                if isBelowFile folder then raise (DirectoryNotFoundException folder)
                fileSystem.CreateDirectory folder)

    /// The systems do not agree on what happens to a folder that is used as a file.
    static member private NoFolder(path: string) =
        FileSystem.Blocking(fun fileSystem ->
            if fileSystem.DirectoryExists path then raise (UnauthorizedAccessException $"{path} is a folder"))

    /// The systems do not agree on what is missing either, nor on a file that is used as a folder.
    static member private Missing(fileSystem: IFileSystem, path: string) : exn =
        let folder = Path.GetDirectoryName(Path.TrimEndingDirectorySeparator(fileSystem.GetFullPath path))
        if isNull folder || fileSystem.DirectoryExists folder then
            FileNotFoundException("it is not there", path)
        else
            DirectoryNotFoundException "it is not there"

    /// Something about a file that is there.
    static member private About(path: string, ask: IFileSystem -> 'A) =
        FileSystem.NoFolder path
        |> Flow.bind (fun () ->
            FileSystem.Blocking(fun fileSystem ->
                if not (fileSystem.FileExists path) then raise (FileSystem.Missing(fileSystem, path))
                ask fileSystem))

    /// Before a file gets this path.
    static member private Room(path: string) =
        FileSystem.NoFolder path
        |> Flow.bind (fun () ->
            FileSystem.Blocking(fun fileSystem ->
                match FileSystem.Missing(fileSystem, path) with
                | :? DirectoryNotFoundException as missing -> raise missing
                | _ -> ()))

    /// For a file that has a new name, or none any more.
    static member private Settled(path: string) =
        Flow.env
        |> Flow.bind (fun (disk: Disk) ->
            FileSystem.Blocking(fun fileSystem ->
                match Path.GetDirectoryName(fileSystem.GetFullPath path) with
                | null
                | "" -> ()
                | folder -> disk.FlushFolder folder))

    /// Nothing when there is no such file.
    static member private Existing(path: string) =
        FileSystem.Blocking(fun fileSystem ->
            try
                Some(fileSystem.ReadAllBytes path)
            with
            | :? FileNotFoundException
            | :? DirectoryNotFoundException -> None)

    [<Elm("FileSystem.Raw.exists"); Needs(typeof<Disk>)>]
    static member Exists(path: string) =
        FileSystem.Work(FileSystem.Blocking(fun disk -> disk.FileExists path || disk.DirectoryExists path))

    [<Elm("FileSystem.Raw.getFullPath"); Needs(typeof<Disk>)>]
    static member GetFullPath(path: string) =
        FileSystem.Work(FileSystem.Blocking(fun disk -> Path.TrimEndingDirectorySeparator(disk.GetFullPath path)))

    [<Elm("FileSystem.Raw.getParent"); Needs(typeof<Disk>)>]
    static member GetParent(path: string) =
        let work =
            FileSystem.Blocking(fun disk ->
                match Path.GetDirectoryName(Path.TrimEndingDirectorySeparator(disk.GetFullPath path)) with
                | null -> Maybe<string>.Nothing.Value :> Maybe<string>
                | parent -> Maybe<string>.Just parent)
        FileSystem.Work work

    /// Tries once. Whoever holds the lock may work for long, so the turn at the disk is not kept meanwhile.
    [<Elm("FileSystem.Raw.whileLocked"); Needs(typeof<Disk>)>]
    static member WhileLocked
        (path: string, body: Task<ElmTuple<string, string>, 'Value>)
        : Task<ElmTuple<string, string>, 'Value> =
        let openLock =
            flow {
                do! FileSystem.Folder path
                let! disk = Flow.env
                return! FileSystem.Blocking(fun _ -> disk.TryLock path)
            }
            |> FileSystem.Work
        let letGo (held: IDisposable option) = Flow.sync (fun () -> held |> Option.iter _.Dispose())
        let work =
            flow {
                let! held = Flow.scopeAcquireRelease openLock.Flow letGo
                match held with
                | Some _ -> return! body.Flow
                | None -> return! Flow.fail (Failures.failure "Busy" "another program has it")
            }
            |> Flow.scoped
        Task<_, _>(work)

    [<Elm("FileSystem.Raw.appendLine"); Needs(typeof<Disk>)>]
    static member AppendLine(path: string, line: string) =
        let work = flow {
            if line.Contains '\n' then return! Flow.fail (Failures.failure "Io" "a line can't have a line break in it")
            let! bytes = FileSystem.Bytes line |> Flow.fromResult
            do! FileSystem.Folder path
            do! FileSystem.Blocking(fun fileSystem -> Lines.append fileSystem path bytes)
            return Unit()
        }
        FileSystem.Work work

    [<Elm("FileSystem.Raw.readLines"); Needs(typeof<Disk>)>]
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
        FileSystem.Work work

    [<Elm("FileSystem.Raw.readAllText"); Needs(typeof<Disk>)>]
    static member ReadAllText(path: string) =
        let work = flow {
            let! bytes = FileSystem.Blocking _.ReadAllBytes(path)
            return! FileSystem.Text bytes |> Flow.fromResult
        }
        FileSystem.Work work

    [<Elm("FileSystem.Raw.writeAllTextAtomic"); Needs(typeof<Disk>)>]
    static member WriteAllTextAtomic(path: string, text: string) =
        let work = flow {
            let! bytes = FileSystem.Bytes text |> Flow.fromResult
            do! FileSystem.NoFolder path
            do! FileSystem.Folder path
            do! Files.writeAtomic path bytes |> Flow.mapError Failures.ofSystem
            do! FileSystem.Settled path
            return Unit()
        }
        FileSystem.Work work

    [<Elm("FileSystem.Raw.readAllBytes"); Needs(typeof<Disk>)>]
    static member ReadAllBytes(path: string) =
        FileSystem.Work(FileSystem.About(path, _.ReadAllBytes(path)) |> Flow.map (fun all -> Bytes(ReadOnlyMemory all)))

    [<Elm("FileSystem.Raw.writeAllBytes"); Needs(typeof<Disk>)>]
    static member WriteAllBytes(path: string, bytes: Bytes) =
        let work = flow {
            do! FileSystem.Room path
            do! FileSystem.Blocking _.WriteAllBytes(path, bytes.Memory.ToArray())
            return Unit()
        }
        FileSystem.Work work

    [<Elm("FileSystem.Raw.getFileLength"); Needs(typeof<Disk>)>]
    static member GetFileLength(path: string) = FileSystem.Work(FileSystem.About(path, _.GetFileLength(path)))

    [<Elm("FileSystem.Raw.getFileLastWriteTimeUtc"); Needs(typeof<Disk>)>]
    static member GetFileLastWriteTimeUtc(path: string) =
        let milliseconds (time: DateTime) = int64 (floor (time - DateTime.UnixEpoch).TotalMilliseconds)
        FileSystem.Work(FileSystem.About(path, _.GetFileLastWriteTimeUtc(path)) |> Flow.map milliseconds)

    [<Elm("FileSystem.Raw.moveFile"); Needs(typeof<Disk>)>]
    static member MoveFile(path: string, newPath: string, overwrites: bool) =
        let work = flow {
            // Without this a missing folder of the first path would seem to be one of the second.
            do!
                FileSystem.About(path, ignore)
                |> Flow.mapError (fun problem ->
                    if problem.Item0 = "DirectoryNotFound" then
                        Failures.failure "FileNotFound" problem.Item1
                    else
                        problem)
            do! FileSystem.Room newPath
            let! isThere = FileSystem.Blocking _.FileExists(newPath)
            if isThere && not overwrites then return! Flow.fail (Failures.failure "Io" "it is there already")
            do! FileSystem.Blocking _.MoveFile(path, newPath, overwrites)
            return Unit()
        }
        FileSystem.Work work

    [<Elm("FileSystem.Raw.createDirectory"); Needs(typeof<Disk>)>]
    static member CreateDirectory(path: string) =
        let work = flow {
            do! FileSystem.Folder path
            let! isFile = FileSystem.Blocking _.FileExists(path)
            if isFile then return! Flow.fail (Failures.failure "Io" "there is a file with this name")
            do! FileSystem.Blocking _.CreateDirectory(path)
            return Unit()
        }
        FileSystem.Work work

    [<Elm("FileSystem.Raw.deleteFile"); Needs(typeof<Disk>)>]
    static member DeleteFile(path: string) =
        let work =
            FileSystem.NoFolder path
            |> Flow.bind (fun () ->
                FileSystem.Blocking(fun fileSystem ->
                    let isThere = fileSystem.FileExists path
                    if isThere then fileSystem.DeleteFile path
                    isThere))
            |> Flow.bind (fun wasThere -> if wasThere then FileSystem.Settled path else Flow.succeed ())
            |> Flow.map Unit
        FileSystem.Work work

    [<Elm("FileSystem.Raw.names"); Needs(typeof<Disk>)>]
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
        FileSystem.Work work
