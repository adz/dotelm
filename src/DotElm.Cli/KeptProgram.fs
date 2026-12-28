/// The program that `dotelm run` made last, kept in the project's obj/ so that it starts at once when nothing has
/// changed. After a power failure the equipment keeps its last outputs until the program is back.
module DotElm.Cli.KeptProgram

open System
open System.Buffers.Binary
open System.IO
open System.Security.Cryptography
open System.Text
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Cli.Sources
open DotElm.Programs

type Program = {
    /// What is said about its sources at every start.
    Notices: string list
    Image: byte array
}

/// What a program is made from, beside its sources.
type Origin = {
    Project: string
    Main: string
    /// The folder with the packages that come with the tool.
    Root: string
    Libraries: string list
    Assemblies: string list
}

let private Mark = SHA256.HashSizeInBytes

/// Each part with its length before it, so that no two lists of parts give the same bytes.
let private digest (parts: string seq) =
    use hash = IncrementalHash.CreateHash HashAlgorithmName.SHA256
    let length = Array.zeroCreate<byte> 4
    for part in parts do
        let bytes = Encoding.UTF8.GetBytes part
        BinaryPrimitives.WriteInt32LittleEndian(length, bytes.Length)
        hash.AppendData length
        hash.AppendData bytes
    hash.GetHashAndReset()

let private files folder pattern depth : Flow<Host, FileSystemError, FileSystemEntry list> = flow {
    let! there = FileSystem.directoryExists folder
    if there then
        let! found = FileSystem.enumerateFileSystemInfos folder pattern depth
        return
            found
            |> Seq.filter (fun file -> file.Kind = FileSystemEntryKind.File)
            |> Seq.sortWith (fun first second -> String.CompareOrdinal(first.FullPath, second.FullPath))
            |> List.ofSeq
    else
        return []
}

/// Files that only a build or an installation writes: their sizes and times say whether they are the same.
let private stamped =
    List.collect (fun (file: FileSystemEntry) -> [
        file.FullPath
        string file.Size
        string file.LastWriteTimeUtc.UtcTicks
    ])

let private stamps folder pattern depth = files folder pattern depth |> Flow.map stamped

/// The packages and libraries in this folder. The compiler in Elm is put beside them when it is made, which can be at
/// any time. It makes the same programs, and its sources are here too.
let private packages root =
    let made = Path.Combine(root, "native", "made") + string Path.DirectorySeparatorChar
    files root "*" SearchOption.AllDirectories
    |> Flow.map (List.filter (fun file -> not (file.FullPath.StartsWith(made, StringComparison.Ordinal))))
    |> Flow.map stamped

/// Files that a person writes, by what they say.
let private texts folder pattern depth = flow {
    let! found = files folder pattern depth
    let! texts = found |> Flow.traverse (fun file -> FileSystem.readAllText file.FullPath)
    return (found, texts) ||> List.map2 (fun file text -> [ file.FullPath; text ]) |> List.concat
}

/// The Elm of a library, as `Catalogs.add` reads it.
let private library folder = flow {
    let folder = Path.GetFullPath folder
    let! manifest = texts folder "elm.json" SearchOption.TopDirectoryOnly
    let! bindings = texts folder "*.bind.json" SearchOption.TopDirectoryOnly
    let! modules = texts (Path.Combine(folder, "src")) "*.elm" SearchOption.AllDirectories
    return folder :: manifest @ bindings @ modules
}

/// The same for the same program, and another one when anything that it is made from is different.
let key (origin: Origin) (sources: SourceFile list) : Flow<Host, FileSystemError, byte array> = flow {
    let project = Path.GetFullPath origin.Project
    let tool = AppContext.BaseDirectory
    let! compiler = stamps tool "*.dll" SearchOption.TopDirectoryOnly
    let! roots =
        List.distinct [ Path.Combine(tool, "libraries"); Path.GetFullPath origin.Root ] |> Flow.traverse packages
    let! settings =
        [ "elm.json"; "dotelm.json" ] |> Flow.traverse (fun name -> texts project name SearchOption.TopDirectoryOnly)
    let! libraries = origin.Libraries |> Flow.traverse library
    // The folder has what the assembly itself needs too.
    let! code =
        origin.Assemblies
        |> Flow.traverse (fun path ->
            let path = Path.GetFullPath path
            stamps (Path.GetDirectoryName path) "*.dll" SearchOption.TopDirectoryOnly
            |> Flow.map (fun found -> path :: found))
    let parts = [
        [ project; origin.Main; string Environment.Version ]
        compiler
        List.concat roots
        List.concat settings
        List.concat libraries
        List.concat code
        sources |> List.collect (fun source -> [ source.Path; source.Text ])
    ]
    return parts |> Seq.collect (fun part -> string part.Length :: part) |> digest
}

/// A file that this keeps for the project.
let fileOf (origin: Origin) (name: string) = Path.Combine(Path.GetFullPath origin.Project, "obj", "dotelm", name)

let private place (origin: Origin) = fileOf origin (origin.Main + ".program")

let private pack (program: Program) =
    let notices = Encoding.UTF8.GetBytes(String.Join('\n', program.Notices))
    let length = Array.zeroCreate<byte> 4
    BinaryPrimitives.WriteInt32LittleEndian(length, notices.Length)
    Array.concat [ length; notices; program.Image ]

let private unpack (content: byte array) : Program =
    let length = BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(content, 0, 4))
    let notices = Encoding.UTF8.GetString(content, 4, length)
    let notices = if notices = "" then [] else List.ofArray (notices.Split '\n')
    { Notices = notices; Image = content[4 + length ..] }

/// The kept program, when it is the one with this key and every byte of it is as it was written. The power may fail
/// while a disk is writing.
let find (origin: Origin) (key: byte array) : Flow<Host, Never, Program option> =
    flow {
        let path = place origin
        let! there = FileSystem.fileExists path
        if not there then
            return None
        else
            let! bytes = FileSystem.readAllBytes path
            let content = bytes[2 * Mark ..]
            let isWhole =
                bytes.Length > 2 * Mark
                && ReadOnlySpan(bytes, 0, Mark).SequenceEqual key
                && ReadOnlySpan(bytes, Mark, Mark).SequenceEqual(SHA256.HashData content)
            return if isWhole then Some(unpack content) else None
    }
    |> Flow.recover (fun _ -> Flow.succeed None)

/// Writes what is kept for a project, when that is still there. A checker that stays may work on when its project is
/// deleted, which must not bring the folder back. So all of it is made before this is called, and only written here.
let internal write (project: string) (path: string) (content: byte array) : Flow<Host, FileSystemError, unit> = flow {
    let! isThere = FileSystem.directoryExists project
    if isThere then
        do! FileSystem.createDirectory (Path.GetDirectoryName path)
        do! Files.writeAtomic path content
}

/// Keeps the program for the next start. Where nothing can be written, that start makes it again.
let keep (origin: Origin) (key: byte array) (program: Program) : Flow<Host, Never, unit> =
    let content = pack program
    write origin.Project (place origin) (Array.concat [ key; SHA256.HashData content; content ])
    |> Flow.recover (fun _ -> Flow.succeed ())
