/// The libraries that come with the tool, and the .NET code of a project's own, built when it has changed.
module DotElm.Cli.Libraries

open System
open System.IO
open System.Text
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Programs

let private foldersIn name =
    FileSystem.getDirectories
        (Path.Combine(AppContext.BaseDirectory, "libraries", name))
        "*"
        SearchOption.TopDirectoryOnly
    |> Flow.map (Array.sort >> List.ofArray)
    |> Host.run
    |> Result.defaultWith (string >> failwith)

/// The folders of those that come with the tool.
let official = foldersIn "packages"

/// The folders of those that only tests can use, because they need the test library.
let officialForTests = foldersIn "test-packages"

/// The .NET code of some of them.
let officialCode = [
    typeof<DotElm.ChildProcess.Raw>.Assembly
    typeof<DotElm.Connection.Raw>.Assembly
    typeof<DotElm.Control.Loop>.Assembly
    typeof<DotElm.Files.Disk>.Assembly
    typeof<DotElm.Simulate.Simulation>.Assembly
    typeof<DotElm.Start.ISettings>.Assembly
    typeof<DotElm.Terminal.ITerminal>.Assembly
    typeof<DotElm.Web.IListen>.Assembly
]

/// When something that a build could read was last written. What builds write themselves does not count.
let rec private written (folder: string) : Flow<Host, FileSystemError, DateTime> = flow {
    let! files = FileSystem.getFiles folder "*" SearchOption.TopDirectoryOnly
    let! ofFiles = files |> Flow.traverse FileSystem.getFileLastWriteTimeUtc
    let! folders = FileSystem.getDirectories folder "*" SearchOption.TopDirectoryOnly
    let! ofFolders =
        folders
        |> Array.filter (fun inner -> not (List.contains (Path.GetFileName inner) [ "bin"; "obj" ]))
        |> Flow.traverse written
    return List.fold max DateTime.MinValue (ofFiles @ ofFolders)
}

/// MSBuild reads this file by itself, so that the project of a library says only what is its own. An editor finds
/// DotElm there too, once the library has been built.
let private givePlatform (project: string) : Flow<Host, FileSystemError, unit> = flow {
    let tool = Security.SecurityElement.Escape AppContext.BaseDirectory
    let! text = FileSystem.readAllText project
    let references =
        // A library in this repository refers to the projects instead.
        if text.Contains "DotElm.Core" then
            ""
        else
            [ "DotElm.Core"; "DotElm.Runtime"; "DotElm.Tasks"; "Axial*"; "FSharp.Core" ]
            |> List.map (fun name -> $"    <Reference Include=\"{tool}{name}.dll\" Private=\"false\" />")
            |> String.concat "\n"
    let path = Path.Combine(Path.GetDirectoryName project, "obj", Path.GetFileName project + ".dotelm.props")
    do! FileSystem.createDirectory (Path.GetDirectoryName path)
    do!
        FileSystem.writeAllText
            path
            $"""<Project>
  <PropertyGroup>
    <CopyLocalLockFileAssemblies>true</CopyLocalLockFileAssemblies>
  </PropertyGroup>
  <ItemGroup>
{references}
  </ItemGroup>
</Project>
"""
}

/// What the last build noted, if nothing has changed since and the files that it names are still there.
let private noted (folder: string) (note: string) : Flow<Host, FileSystemError, string list option> = flow {
    let! exists = FileSystem.fileExists note
    if not exists then
        return None
    else
        match! FileSystem.readAllLines note |> Flow.map List.ofArray with
        | tool :: files when tool = AppContext.BaseDirectory ->
            let! there = files |> Flow.traverse FileSystem.fileExists
            let! changed = written folder
            let! since = FileSystem.getFileLastWriteTimeUtc note
            return if List.forall id there && changed < since then Some files else None
        | _ -> return None
}

/// The note counts from when the work started, as a file could be changed during it.
let private takeNote (note: string) (started: DateTimeOffset) files : Flow<Host, FileSystemError, unit> = flow {
    do! FileSystem.createDirectory (Path.GetDirectoryName note)
    do! FileSystem.writeAllLines note (AppContext.BaseDirectory :: files)
    do! FileSystem.setFileLastWriteTimeUtc note started.UtcDateTime
}

let private notStarted (project: string) (reason: string) =
    $"{project} needs the .NET SDK to be built, and dotnet could not be started: {reason}"

/// The files of the packages and projects that a library's own project refers to. Nothing has to be compiled for that.
let private referencesOf (project: string) (folder: string) : Flow<Host, string, string list> =
    let arguments = [
        "msbuild"
        project
        "-restore"
        "-nologo"
        "-verbosity:quiet"
        "-target:ResolveReferences"
        "-getItem:ReferenceCopyLocalPaths"
    ]
    Tools.run "dotnet" arguments folder ""
    |> Flow.map (fun output ->
        use document = JsonDocument.Parse(output: byte array)
        [
            for item in
                document.RootElement.GetProperty("Items").GetProperty("ReferenceCopyLocalPaths").EnumerateArray() do
                let path = item.GetProperty("FullPath").GetString()
                // Those in a folder of their own have an application's texts in other languages.
                let isText =
                    match item.TryGetProperty "DestinationSubPath" with
                    | true, place -> place.GetString().Replace('\\', '/').Contains '/'
                    | _ -> false
                if path.EndsWith ".dll" && not isText then path
        ])
    |> Flow.mapError (function
        | Tools.Problem.NotStarted reason -> notStarted project reason
        | Tools.Problem.Refused reason
        | Tools.Problem.Interrupted reason -> $"What {project} refers to could not be found:\n{reason}")

/// What dotnet says without an SDK is long, and doesn't name what is missing in its first lines.
let private notBuilt (project: string) (reason: string) =
    if reason.Contains "No .NET SDKs were found" || reason.Contains "SDK was not found" then
        $"{project} is .NET code, and building that needs the .NET SDK. The dotnet that was found has no fitting one: "
        + "install the SDK, or say with DOTNET_ROOT where it is."
    else
        $"{project} could not be built:\n{reason}"

let private buildWith extra (project: string) (folder: string) : Flow<Host, string, string> =
    let arguments =
        // It runs in the folder of the project, where a path from here means something else.
        [ "build"; Path.GetFullPath project; "-t:Build"; "-restore"; "-nologo"; "-v:quiet"; "-getProperty:TargetPath" ]
        @ extra
    Tools.run "dotnet" arguments folder ""
    |> Flow.map (fun output -> (Encoding.UTF8.GetString output).Trim())
    |> Flow.mapError (function
        | Tools.Problem.NotStarted reason -> notStarted project reason
        | Tools.Problem.Refused reason
        | Tools.Problem.Interrupted reason -> notBuilt project reason)

let private build = buildWith []

let internal buildGenerated = buildWith [ "-p:ImportDirectoryBuildProps=false"; "-p:ImportDirectoryBuildTargets=false" ]

let private projectIn (folder: string) : Flow<Host, string, string option> = flow {
    let files pattern = FileSystem.getFiles folder pattern SearchOption.TopDirectoryOnly |> Flow.mapError string
    let! fsharp = files "*.fsproj"
    let! csharp = files "*.csproj"
    match List.ofArray (Array.append fsharp csharp) with
    | [] -> return None
    | [ project ] -> return Some project
    | _ -> return! Error $"{folder} has several .NET projects. A library has at most one."
}

/// The assemblies that a library's .NET project refers to, such as those of a NuGet package.
let references (folder: string) : Flow<Host, string, string list> = flow {
    match! projectIn folder with
    | None -> return []
    | Some project ->
        let note = Path.Combine(folder, "obj", "dotelm-references.txt")
        match! noted folder note |> Flow.mapError string with
        | Some files -> return files
        | None ->
            let! started = Clock.now
            do! givePlatform project |> Flow.mapError string
            let! files = referencesOf (Path.GetFullPath project) folder
            do! takeNote note started files |> Flow.mapError string
            return files
}

/// The assembly with a library's .NET code, or nothing when it is Elm alone.
let assembly (folder: string) : Flow<Host, string, string option> = flow {
    match! projectIn folder with
    | None -> return None
    | Some project ->
        // Where the last build put it, so that MSBuild need not start to say so.
        let note = Path.Combine(folder, "obj", "dotelm.txt")
        let failed (problem: FileSystemError) = $"{project} could not be built: {problem}"
        match! noted folder note |> Flow.mapError failed with
        | Some [ target ] -> return Some target
        | _ ->
            let! started = Clock.now
            do! givePlatform project |> Flow.mapError failed
            let! target = build project folder
            let purity = ForeignPurity.check target
            for warning in purity.Warnings do
                Say.asideLine $"{project}: {warning}"
            if not purity.Mistakes.IsEmpty then
                return!
                    Error(purity.Mistakes |> List.map (fun mistake -> $"{project}: {mistake}") |> String.concat "\n")
            do! takeNote note started [ target ] |> Flow.mapError failed
            return Some target
}
