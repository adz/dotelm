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

let private inFolder (root: string) (part: string) : SourceFile list =
    let folder = Path.Combine(root, part)
    if not (Directory.Exists folder) then
        []
    else
        [
            for path in
                Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories)
                |> Array.sortWith (fun a b -> String.CompareOrdinal(a, b)) do
                let relative = Path.GetRelativePath(folder, path).Replace('\\', '/')
                {
                    Id = {
                        Package = package
                        Name = relative.Substring(0, relative.Length - 4).Split '/' |> List.ofArray
                    }
                    Path = part + "/" + relative
                    Text = File.ReadAllText path
                }
        ]

/// The whole path of a source, for a debugger. The packages that come with the tool have no file, and keep their short one.
let place root (path: string) =
    let own = Path.Combine(root, path)
    if File.Exists own then Path.GetFullPath own
    elif File.Exists path then Path.GetFullPath path
    else path

/// Every Elm file under the project's `src`, named by where it is.
let sources root = inFolder root "src"

/// Properties use their own source roots, not extra segments in their module names.
let checks root = sources root @ inFolder root "checks" @ inFolder root "tests"
