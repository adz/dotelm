/// Finds an application's sources and the libraries that come with this tool.
module DotElm.Cli.Project

open System
open System.IO
open DotElm.Compiler.Checking

/// Verification alone loads the bundled test catalog; application checking keeps its ordinary package scope.
let withTests catalog =
    Bootstrap.includePinned "verification-signatures" (Path.Combine(AppContext.BaseDirectory, "libraries")) catalog

let package = "app"

/// The libraries beside the program, unless others are asked for.
let libraries = Path.Combine(AppContext.BaseDirectory, "libraries")

/// A file as it was last read.
type private Known = { Size: int64; Written: DateTime; Source: SourceFile }

/// Reads the Elm files under some folders of a project, and again only those whose size or time has changed.
type Reader(root: string, parts: string list) =
    let mutable known: Map<string, Known> = Map.empty

    let read part folder path =
        let info = FileInfo path
        match Map.tryFind path known with
        | Some before when before.Size = info.Length && before.Written = info.LastWriteTimeUtc -> before
        | _ ->
            let relative = Path.GetRelativePath(folder, path).Replace('\\', '/')
            {
                Size = info.Length
                Written = info.LastWriteTimeUtc
                Source = {
                    Id = {
                        Package = package
                        Name = relative.Substring(0, relative.Length - 4).Split '/' |> List.ofArray
                    }
                    Path = part + "/" + relative
                    Text = File.ReadAllText path
                }
            }

    member _.Read() : SourceFile list =
        let files = [
            for part in parts do
                let folder = Path.Combine(root, part)
                if Directory.Exists folder then
                    for path in
                        Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories)
                        |> Array.sortWith (fun a b -> String.CompareOrdinal(a, b)) do
                        path, read part folder path
        ]
        // A file can change twice within one tick of the disk's clock, so one written just now is read again next time.
        let settled = DateTime.UtcNow - TimeSpan.FromSeconds 2.
        known <- files |> List.filter (fun (_, file) -> file.Written <= settled) |> Map.ofList
        files |> List.map (fun (_, file) -> file.Source)

    /// The same, or nothing while an editor is replacing a file.
    member this.TryRead() =
        try
            Some(this.Read())
        with :? IOException ->
            None

/// The whole path of a source, for a debugger. The packages that come with the tool have no file, and keep their short one.
let place root (path: string) =
    let own = Path.Combine(root, path)
    if File.Exists own then Path.GetFullPath own
    elif File.Exists path then Path.GetFullPath path
    else path

/// Where a program is, and where its properties and tests are: those are not part of their modules' names.
let private program, private everything = [ "src" ], [ "src"; "checks"; "tests" ]

let sourcesReader root = Reader(root, program)
let checksReader root = Reader(root, everything)

/// Every Elm file under the project's `src`, named by where it is.
let sources root = (sourcesReader root).Read()

/// And those of its properties and tests.
let checks root = (checksReader root).Read()
