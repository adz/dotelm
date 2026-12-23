/// The libraries that a project names in its dotelm.json, with the .NET code of each built when it has changed.
module DotElm.Cli.Libraries

open System
open System.IO
open System.Text
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Programs

let private settings = "dotelm.json"

/// The ones that come with the tool, which every program may use.
let builtIn = [
    for name in [ "control"; "modbus"; "terminal" ] ->
        Path.Combine(AppContext.BaseDirectory, "libraries", "builtin", name)
]

let builtInCode = [
    typeof<DotElm.Control.Loop>.Assembly
    typeof<DotElm.Modbus.IModbus>.Assembly
    typeof<DotElm.Terminal.ITerminal>.Assembly
]

/// The folders that a dotelm.json with this text names. They are given from the folder that it is in.
let private folders (path: string) (text: string) : Result<string list, string> =
    try
        use document = JsonDocument.Parse text
        let unknown = [
            for part in document.RootElement.EnumerateObject() do
                if part.Name <> "libraries" then part.Name
        ]
        match unknown, document.RootElement.TryGetProperty "libraries" with
        | name :: _, _ -> Error $"{path}: \"{name}\" means nothing here. It can only have \"libraries\"."
        | [], (false, _) -> Ok []
        | [], (true, found) ->
            Ok [
                for folder in found.EnumerateArray() ->
                    Path.GetFullPath(folder.GetString(), Path.GetDirectoryName(Path.GetFullPath path))
            ]
    with
    | :? JsonException as error -> Error $"{path}: {error.Message}"
    | :? InvalidOperationException ->
        Error $"{path}: it must be like {{ \"libraries\": [ \"../plant\" ] }}, with the folders as text."

/// The folders that `{ "libraries": [ "../plant" ] }` names, from the project's folder.
let named (project: string) : Flow<Host, string, string list> = flow {
    let path = Path.Combine(project, settings)
    let! there = FileSystem.fileExists path |> Flow.mapError string
    if there then
        let! text = FileSystem.readAllText path |> Flow.mapError string
        let! folders = folders path text
        for folder in folders do
            let! there = FileSystem.directoryExists folder |> Flow.mapError string
            if not there then return! Error $"{path}: there is no folder {folder}."
        return folders
    else
        return []
}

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

/// Where the last build put the assembly, if nothing has changed since.
let private current (folder: string) (note: string) : Flow<Host, FileSystemError, string option> = flow {
    let! noted = FileSystem.fileExists note
    if not noted then
        return None
    else
        match! FileSystem.readAllLines note with
        | [| tool; target |] when tool = AppContext.BaseDirectory ->
            let! built = FileSystem.fileExists target
            let! changed = written folder
            let! noted = FileSystem.getFileLastWriteTimeUtc note
            return if built && changed < noted then Some target else None
        | _ -> return None
}

let private build (project: string) (folder: string) : Flow<Host, string, string> =
    let arguments = [ "build"; project; "-t:Build"; "-restore"; "-nologo"; "-v:quiet"; "-getProperty:TargetPath" ]
    Tools.run "dotnet" arguments folder ""
    |> Flow.map (fun output -> (Encoding.UTF8.GetString output).Trim())
    |> Flow.mapError (function
        | Tools.Problem.NotStarted reason ->
            $"{project} needs the .NET SDK to be built, and dotnet could not be started: {reason}"
        | Tools.Problem.Refused reason
        | Tools.Problem.Interrupted reason -> $"{project} could not be built:\n{reason}")

/// The assembly with a library's .NET code, or nothing when it is Elm alone.
let assembly (folder: string) : Flow<Host, string, string option> = flow {
    let files pattern = FileSystem.getFiles folder pattern SearchOption.TopDirectoryOnly |> Flow.mapError string
    let! fsharp = files "*.fsproj"
    let! csharp = files "*.csproj"
    match List.ofArray (Array.append fsharp csharp) with
    | [] -> return None
    | _ :: _ :: _ -> return! Error $"{folder} has several .NET projects. A library has at most one."
    | [ project ] ->
        // Where the last build put it, so that MSBuild need not start to say so.
        let note = Path.Combine(folder, "obj", "dotelm.txt")
        let failed (problem: FileSystemError) = $"{project} could not be built: {problem}"
        match! current folder note |> Flow.mapError failed with
        | Some target -> return Some target
        | None ->
            let! started = Clock.now
            do! givePlatform project |> Flow.mapError failed
            let! target = build project folder
            do! FileSystem.createDirectory (Path.GetDirectoryName note) |> Flow.mapError failed
            do! FileSystem.writeAllLines note [ AppContext.BaseDirectory; target ] |> Flow.mapError failed
            do! FileSystem.setFileLastWriteTimeUtc note started.UtcDateTime |> Flow.mapError failed
            return Some target
}
