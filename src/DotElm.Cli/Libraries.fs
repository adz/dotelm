/// The libraries that a project names in its dotelm.json, with the .NET code of each built when it has changed.
module DotElm.Cli.Libraries

open System
open System.IO
open System.Text
open System.Text.Json
open DotElm.Programs

let private settings = "dotelm.json"

/// The ones that come with the tool, which every program may use.
let builtIn = [
    for name in [ "control"; "modbus"; "terminal" ] ->
        Path.Combine(AppContext.BaseDirectory, "libraries", "platform", name)
]

let builtInCode = [
    typeof<DotElm.Control.Loop>.Assembly
    typeof<DotElm.Modbus.IModbus>.Assembly
    typeof<DotElm.Terminal.ITerminal>.Assembly
]

/// The folders that `{ "libraries": [ "../plant" ] }` names, from the project's folder.
let named (project: string) : Result<string list, string> =
    let path = Path.Combine(project, settings)
    if not (File.Exists path) then
        Ok []
    else
        try
            use document = JsonDocument.Parse(File.ReadAllText path)
            let unknown = [
                for part in document.RootElement.EnumerateObject() do
                    if part.Name <> "libraries" then part.Name
            ]
            match unknown, document.RootElement.TryGetProperty "libraries" with
            | name :: _, _ -> Error $"{path}: \"{name}\" means nothing here. It can only have \"libraries\"."
            | [], (false, _) -> Ok []
            | [], (true, found) ->
                let folders = [
                    for folder in found.EnumerateArray() ->
                        Path.GetFullPath(folder.GetString(), Path.GetFullPath project)
                ]
                match folders |> List.tryFind (Directory.Exists >> not) with
                | Some missing -> Error $"{path}: there is no folder {missing}."
                | None -> Ok folders
        with
        | :? JsonException as error -> Error $"{path}: {error.Message}"
        | :? InvalidOperationException ->
            Error $"{path}: it must be like {{ \"libraries\": [ \"../plant\" ] }}, with the folders as text."

/// Everything a build could read, without what builds write.
let rec private written (folder: string) : DateTime seq = seq {
    for path in Directory.EnumerateFiles folder do
        File.GetLastWriteTimeUtc path
    for inner in Directory.EnumerateDirectories folder do
        match Path.GetFileName inner with
        | "bin"
        | "obj" -> ()
        | _ -> yield! written inner
}

/// MSBuild reads this file by itself, so that the project of a library says only what is its own. An editor finds
/// DotElm there too, once the library has been built.
let private givePlatform (project: string) =
    let tool = Security.SecurityElement.Escape AppContext.BaseDirectory
    let references =
        // A library in this repository refers to the projects instead.
        if File.ReadAllText(project).Contains "DotElm.Core" then
            ""
        else
            String.Join(
                "\n",
                [
                    for name in [ "DotElm.Core"; "DotElm.Runtime"; "DotElm.Tasks"; "Axial*"; "FSharp.Core" ] ->
                        $"    <Reference Include=\"{tool}{name}.dll\" Private=\"false\" />"
                ]
            )
    let path = Path.Combine(Path.GetDirectoryName project, "obj", Path.GetFileName project + ".dotelm.props")
    Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
    File.WriteAllText(
        path,
        $"""<Project>
  <PropertyGroup>
    <CopyLocalLockFileAssemblies>true</CopyLocalLockFileAssemblies>
  </PropertyGroup>
  <ItemGroup>
{references}
  </ItemGroup>
</Project>
"""
    )

/// The assembly with a library's .NET code, or nothing when it is Elm alone.
let assembly (folder: string) : Result<string option, string> =
    match [ yield! Directory.GetFiles(folder, "*.fsproj"); yield! Directory.GetFiles(folder, "*.csproj") ] with
    | [] -> Ok None
    | _ :: _ :: _ -> Error $"{folder} has several .NET projects. A library has at most one."
    | [ project ] ->
        // Where the last build put it, so that MSBuild need not start to say so.
        let note = Path.Combine(folder, "obj", "dotelm.txt")
        let tool = AppContext.BaseDirectory
        let last = if File.Exists note then File.ReadAllLines note else [||]
        let current =
            last.Length = 2
            && last[0] = tool
            && File.Exists last[1]
            && Seq.max (written folder) < File.GetLastWriteTimeUtc note
        if current then
            Ok(Some last[1])
        else
            let started = DateTime.UtcNow
            givePlatform project
            let arguments = [
                "build"
                project
                "-t:Build"
                "-restore"
                "-nologo"
                "-v:quiet"
                "-getProperty:TargetPath"
            ]
            match Tools.run "dotnet" arguments folder "" with
            | Ok output ->
                let target = (Encoding.UTF8.GetString output).Trim()
                Directory.CreateDirectory(Path.GetDirectoryName note) |> ignore
                File.WriteAllLines(note, [ tool; target ])
                File.SetLastWriteTimeUtc(note, started)
                Ok(Some target)
            | Error(Tools.Problem.NotStarted reason) ->
                Error $"{project} needs the .NET SDK to be built, and dotnet could not be started: {reason}"
            | Error(Tools.Problem.Refused reason)
            | Error(Tools.Problem.Interrupted reason) -> Error $"{project} could not be built:\n{reason}"
