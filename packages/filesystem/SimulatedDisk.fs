namespace DotElm.Files

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Text
open Axial
open Axial.FileSystem

/// What was done to a file and may still be lost.
type private Change =
    | Wrote of position: int * bytes: byte array
    | Resized of length: int

/// A file apart from its name, as a file that is open keeps its content when it is renamed.
type private Content() =
    let apply (bytes: byte array) change =
        match change with
        | Resized length -> Array.init length (fun at -> if at < bytes.Length then bytes[at] else 0uy)
        | Wrote(position, added) ->
            let made = Array.zeroCreate (max bytes.Length (position + added.Length))
            bytes.CopyTo(made, 0)
            added.CopyTo(made, position)
            made
    let mutable safe = Array.empty<byte>
    let mutable now = Array.empty<byte>
    let pending = List<Change>()
    member _.Now = now
    member val Written = DateTime.UnixEpoch with get, set
    member _.Do change =
        now <- apply now change
        pending.Add change
    member _.Flush() =
        safe <- now
        pending.Clear()
    /// The power went off. The first changes since the last flush may be there, and a beginning of the next one.
    member _.Lose(pick: int -> int) =
        let kept = pick (pending.Count + 1)
        let whole = pending |> Seq.take kept |> Seq.fold apply safe
        now <-
            if kept = pending.Count then
                whole
            else
                match pending[kept] with
                | Wrote(position, bytes) -> apply whole (Wrote(position, bytes[.. pick (bytes.Length + 1) - 1]))
                | Resized _ -> whole
        safe <- now
        pending.Clear()

type private Naming =
    | Named of path: string * content: Content
    | Moved of source: string * target: string
    | Removed of path: string

/// The disk of a simulated computer. What is written can be read at once, but only what is flushed is safe: when the
/// power goes off, the seed decides how much of the rest is there. A new file is safe with its first flush, as on ext4,
/// XFS and Btrfs. A new name for a file, and its removal, may be lost.
[<Sealed>]
type SimulatedDisk(power: DotElm.Core.Power) as this =
    let random = power.Seed
    let apply (names: Dictionary<string, Content>) naming =
        match naming with
        | Named(path, content) -> names[path] <- content
        | Removed path -> names.Remove path |> ignore
        | Moved(source, target) ->
            match names.TryGetValue source with
            | true, content ->
                names.Remove source |> ignore
                names[target] <- content
            | _ -> ()
    let mutable names = Dictionary<string, Content>()
    let mutable safeNames = Dictionary<string, Content>()
    let pending = List<Naming>()
    let parent path = Path.GetDirectoryName(path: string)
    /// A path as a person knows it: from the current folder, and without the random part of the name that a file has
    /// until it is whole.
    let shown (path: string) =
        match Path.GetRelativePath(Environment.CurrentDirectory, path), Path.GetExtension path with
        | ".", _ -> "of the program"
        | _, ".tmp" -> "a temporary file"
        | short, _ -> short
    let folders = HashSet<string>()
    let locks = Dictionary<string, obj>()
    let rec makeFolder path = if not (isNull path) && folders.Add path then makeFolder (parent path)
    // Paths without a beginning mean the same as they do for Axial.
    do makeFolder Environment.CurrentDirectory
    let mutable failing = 0
    let fileSystem = lazy SimulatedCalls.Make this
    let name naming =
        apply names naming
        pending.Add naming

    let restart () =
        for naming in Seq.take (random.Pick(pending.Count + 1)) pending do
            apply safeNames naming
        pending.Clear()
        for content in HashSet safeNames.Values do
            content.Lose random.Pick
        names <- Dictionary safeNames
        lock locks locks.Clear
    // The computer starts again with what was safe, and what the seed lets it have of the rest.
    do power.WhenRestarted(Action restart)

    /// The disk of a computer with nothing else in it.
    new(seed: int64) = SimulatedDisk(DotElm.Core.Power(DotElm.Core.Seed seed))

    member _.FileSystem = fileSystem.Value
    member _.Power = power
    /// What the files say about when they were written.
    member val Now: unit -> DateTime = (fun () -> DateTime.UnixEpoch) with get, set

    /// Of a hundred changes, so many fail, as on a disk that is full or worn. The seed decides which. What fails while
    /// it is written may be there in part.
    member _.Failing
        with set percent = failing <- percent

    member private _.Running() = power.Check()
    /// Before each change: here the power may go off.
    member private _.Step(what: string) =
        power.Step what
        if failing > 0 && random.Pick 100 < failing then raise (IOException "The disk is full.")

    member internal _.Full path = Path.GetFullPath(path: string)
    member internal this.TryLock path =
        this.Running()
        let path = this.Full path
        lock locks (fun () ->
            if locks.ContainsKey path then
                None
            else
                if not (names.ContainsKey path) then
                    this.Step $"make {shown path}"
                    name (Named(path, Content()))
                let owner = obj ()
                locks.Add(path, owner)
                Some
                    { new IDisposable with
                        member _.Dispose() =
                            lock locks (fun () ->
                                match locks.TryGetValue path with
                                | true, current when obj.ReferenceEquals(current, owner) ->
                                    locks.Remove path |> ignore
                                | _ -> ())
                    })
    member private this.Find path =
        this.Running()
        match names.TryGetValue(this.Full path) with
        | true, content -> content
        | _ when folders.Contains(this.Full path) -> raise (UnauthorizedAccessException $"{path} is a folder")
        | _ when folders.Contains(parent (this.Full path)) -> raise (FileNotFoundException($"No file {path}", path))
        | _ -> raise (DirectoryNotFoundException $"No folder for {path}")
    member internal this.Read path = (this.Find path).Now
    member internal this.Written path = (this.Find path).Written
    member internal this.HasFile path =
        this.Running()
        names.ContainsKey(this.Full path)
    member internal this.HasFolder path =
        this.Running()
        folders.Contains(this.Full path)
    member internal this.Files folder =
        if not (this.HasFolder folder) then raise (DirectoryNotFoundException $"No folder {folder}")
        [|
            for path in names.Keys do
                if parent path = this.Full folder then path
        |]
    member internal this.MakeFolder path =
        if not (this.HasFolder path) then
            this.Step $"make the folder {shown path}"
            makeFolder (this.Full path)
    member internal this.Delete path =
        this.Step $"delete {shown path}"
        if names.ContainsKey(this.Full path) then name (Removed(this.Full path))
    member internal this.Move(source, target, overwrite) =
        this.Step $"rename {shown source} to {shown target}"
        this.Find source |> ignore
        if not overwrite && this.HasFile target then raise (IOException $"There is a file {target} already.")
        name (Moved(this.Full source, this.Full target))
    /// The names in a folder are safe, with what happened to them in this order.
    member internal this.FlushFolder folder =
        this.Step $"flush the folder {shown folder}"
        let isIn path = parent path = this.Full folder
        let isHere =
            function
            | Named(path, _)
            | Removed path -> isIn path
            | Moved(source, target) -> isIn source || isIn target
        for naming in Seq.filter isHere pending do
            apply safeNames naming
        pending.RemoveAll isHere |> ignore
    member internal this.Open(path, mode: FileMode) : FileStream =
        let path = this.Full path
        let isThere = this.HasFile path
        if this.HasFolder path then raise (UnauthorizedAccessException $"{path} is a folder")
        match mode with
        | FileMode.CreateNew when isThere -> raise (IOException $"There is a file {path} already.")
        | FileMode.Open when not isThere -> this.Find path |> ignore
        | _ when not isThere && not (folders.Contains(parent path)) ->
            raise (DirectoryNotFoundException $"No folder for {path}")
        | _ -> ()
        if not isThere then
            this.Step $"make {shown path}"
            name (Named(path, Content()))
        let content = names[path]
        content.Written <- this.Now()
        let change what =
            try
                this.Step $"write to {shown path}"
                content.Do what
                content.Written <- this.Now()
            with _ when not power.IsOff ->
                match what with
                | Wrote(position, bytes) -> content.Do(Wrote(position, bytes[.. random.Pick(bytes.Length + 1) - 1]))
                | Resized _ -> ()
                reraise ()
        let flush () =
            this.Step $"flush {shown path}"
            content.Flush()
            // The file's first name is on the disk with it.
            pending
            |> Seq.tryFindIndex (function
                | Named(_, other) -> obj.ReferenceEquals(other, content)
                | _ -> false)
            |> Option.iter (fun at ->
                apply safeNames pending[at]
                pending.RemoveAt at)
        if mode = FileMode.Create || mode = FileMode.Truncate then change (Resized 0)
        new SimulatedFile((fun () -> content.Now), change, flush)

/// An open file. Axial gives a `FileStream`, which has to have a real file: an empty one that nothing is written to.
and [<Sealed>] private SimulatedFile(read: unit -> byte array, change: Change -> unit, flush: unit -> unit) =
    inherit
        FileStream(
            Path.GetTempFileName(),
            FileMode.Open,
            FileAccess.ReadWrite,
            FileShare.None,
            1,
            FileOptions.DeleteOnClose
        )
    let mutable position = 0L
    override _.Length = int64 (read ()).Length
    override _.Position
        with get () = position
        and set at = position <- at
    override this.Seek(offset, from) =
        position <-
            match from with
            | SeekOrigin.Begin -> offset
            | SeekOrigin.Current -> position + offset
            | _ -> this.Length + offset
        position
    override _.SetLength length = change (Resized(int length))
    override _.Read(into: Span<byte>) : int =
        let bytes = read ()
        let count = max 0 (min into.Length (bytes.Length - int position))
        bytes.AsSpan(int position, count).CopyTo into
        position <- position + int64 count
        count
    override this.Read(into: byte array, offset: int, count: int) : int = this.Read(Span(into, offset, count))
    override _.Write(bytes: ReadOnlySpan<byte>) =
        change (Wrote(int position, bytes.ToArray()))
        position <- position + int64 bytes.Length
    override this.Write(bytes: byte array, offset: int, count: int) = this.Write(ReadOnlySpan(bytes, offset, count))
    override _.Flush(toDisk: bool) = if toDisk then flush ()
    override _.Flush() = ()

/// Axial's `IFileSystem` has over a hundred functions. Those about paths alone are the real ones, and what the
/// simulated disk does not have says so.
and private SimulatedCalls() =
    inherit DispatchProxy()
    member val Disk = Unchecked.defaultof<SimulatedDisk> with get, set
    static member Make disk =
        let made = DispatchProxy.Create<IFileSystem, SimulatedCalls>()
        (box made :?> SimulatedCalls).Disk <- disk
        made
    override this.Invoke(called, given) =
        let disk = this.Disk
        let path at = given[at] :?> string
        let lines () = [|
            use reader = new StreamReader(new MemoryStream(disk.Read(path 0)))
            while not reader.EndOfStream do
                reader.ReadLine()
        |]
        let text () =
            use reader = new StreamReader(new MemoryStream(disk.Read(path 0)))
            reader.ReadToEnd()
        let write (bytes: byte array) =
            use file = disk.Open(path 0, FileMode.Create)
            file.Write(ReadOnlySpan bytes)
        // The same as `FileSystem.live` does with its files.
        let later (work: unit -> 'A) : Flow<unit, FileSystemError, 'A> =
            Flow.attemptBlocking (fun _ -> work ()) |> Flow.mapError (FileSystemError.fromException (Some(path 0)))
        match called.Name with
        | "ReadAllBytes" -> box (Array.copy (disk.Read(path 0)))
        | "ReadAllBytesAsync" -> later (fun () -> Array.copy (disk.Read(path 0)))
        | "ReadAllText" when given.Length = 1 -> text ()
        | "ReadAllTextAsync" -> later text
        | "ReadAllLines" when given.Length = 1 -> lines ()
        | "ReadAllLinesAsync" -> later lines
        | "WriteAllText" when given.Length = 2 ->
            write (UTF8Encoding(false).GetBytes(path 1))
            null
        | "WriteAllTextAsync" -> later (fun () -> write (UTF8Encoding(false).GetBytes(path 1)))
        | "FileExists" -> disk.HasFile(path 0)
        | "DirectoryExists" -> disk.HasFolder(path 0)
        | "GetFiles" when path 1 = "*" -> disk.Files(path 0)
        | "GetFileLength" -> int64 (disk.Read(path 0)).Length
        | "GetFileLastWriteTimeUtc" -> disk.Written(path 0)
        | "WriteAllBytes" ->
            write (given[1] :?> byte array)
            null
        | "CreateDirectory" ->
            disk.MakeFolder(path 0)
            null
        | "DeleteFile" ->
            disk.Delete(path 0)
            null
        | "MoveFile" ->
            disk.Move(path 0, path 1, unbox given[2])
            null
        | "OpenFile" -> disk.Open(path 0, unbox given[1])
        | "GetFullPath" -> disk.Full(path 0)
        // There are no links, and no permissions.
        | "GetSymbolicLinkTarget"
        | "ResolveSymbolicLinkTarget"
        | "CopyPermissions" -> null
        | "Combine"
        | "GetDirectoryName"
        | "GetFileName"
        | "GetExtension"
        | "GetFileNameWithoutExtension"
        | "GetPathRoot" -> called.Invoke(Axial.FileSystem.FileSystem.live, given)
        | other -> raise (NotSupportedException $"A simulated disk has no {other} yet.")
