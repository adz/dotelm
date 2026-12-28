namespace DotElm.Files

open System
open System.Collections.Generic
open System.IO
open System.Reflection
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
type SimulatedDisk(seed: int64) as this =
    let random = DotElm.Core.Seed seed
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
    let folders = HashSet<string>()
    let rec makeFolder path = if not (isNull path) && folders.Add path then makeFolder (parent path)
    // Paths without a beginning mean the same as they do for Axial.
    do makeFolder Environment.CurrentDirectory
    let mutable steps = 0
    let mutable cutAt = Int32.MaxValue
    let fileSystem = lazy SimulatedCalls.Make this
    let name naming =
        apply names naming
        pending.Add naming

    member _.FileSystem = fileSystem.Value
    /// How often something was changed on this disk.
    member _.Steps = steps
    member _.IsOff = steps >= cutAt
    /// The power goes off in place of the change with this number, counted from 0.
    member _.CutAt
        with set step = cutAt <- step

    /// The computer starts again, with what was safe and what the seed lets it have of the rest.
    member _.Restart() =
        for naming in Seq.take (random.Pick(pending.Count + 1)) pending do
            apply safeNames naming
        pending.Clear()
        for content in HashSet safeNames.Values do
            content.Lose random.Pick
        names <- Dictionary safeNames
        cutAt <- Int32.MaxValue

    member private _.Running() = if steps >= cutAt then raise (IOException "The computer is off.")
    /// Before each change: here the power may go off.
    member private this.Step() =
        this.Running()
        steps <- steps + 1

    member internal _.Full path = Path.GetFullPath(path: string)
    member private this.Find path =
        this.Running()
        match names.TryGetValue(this.Full path) with
        | true, content -> content
        | _ when folders.Contains(parent (this.Full path)) -> raise (FileNotFoundException($"No file {path}", path))
        | _ -> raise (DirectoryNotFoundException $"No folder for {path}")
    member internal this.Read path = (this.Find path).Now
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
            this.Step()
            makeFolder (this.Full path)
    member internal this.Delete path =
        this.Step()
        if names.ContainsKey(this.Full path) then name (Removed(this.Full path))
    member internal this.Move(source, target, overwrite) =
        this.Step()
        this.Find source |> ignore
        if not overwrite && this.HasFile target then raise (IOException $"There is a file {target} already.")
        name (Moved(this.Full source, this.Full target))
    /// The names in a folder are safe, with what happened to them in this order.
    member internal this.FlushFolder folder =
        this.Step()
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
        match mode with
        | FileMode.CreateNew when isThere -> raise (IOException $"There is a file {path} already.")
        | FileMode.Open when not isThere -> this.Find path |> ignore
        | _ when not isThere && not (folders.Contains(parent path)) ->
            raise (DirectoryNotFoundException $"No folder for {path}")
        | _ -> ()
        if not isThere then
            this.Step()
            name (Named(path, Content()))
        let content = names[path]
        let change what =
            this.Step()
            content.Do what
        let flush () =
            this.Step()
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
        match called.Name with
        | "ReadAllBytes" -> box (Array.copy (disk.Read(path 0)))
        | "FileExists" -> disk.HasFile(path 0)
        | "DirectoryExists" -> disk.HasFolder(path 0)
        | "GetFiles" when path 1 = "*" -> disk.Files(path 0)
        | "GetFileLength" -> int64 (disk.Read(path 0)).Length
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
