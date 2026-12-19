/// Finds an application's sources and the libraries that come with this tool.
module Termacy.Elm.Cli.Project

open System
open System.IO
open Termacy.Elm.Compiler.Checking

let package = "app"

/// The libraries beside the program, unless others are asked for.
let libraries = Path.Combine(AppContext.BaseDirectory, "libraries")

let private inFolder (root: string) (part: string) : SourceFile list =
    let folder = Path.Combine(root, part)
    if not (Directory.Exists folder) then []
    else
        [ for path in Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories) |> Array.sortWith (fun a b -> String.CompareOrdinal(a, b)) do
            let relative = Path.GetRelativePath(folder, path).Replace('\\', '/')
            { Id = { Package = package; Name = relative.Substring(0, relative.Length - 4).Split '/' |> List.ofArray }
              Path = part + "/" + relative; Text = File.ReadAllText path } ]

/// Every Elm file under the project's `src`, named by where it is.
let sources root = inFolder root "src"

/// Properties use their own source roots, not extra segments in their module names.
let checks root = sources root @ inFolder root "checks" @ inFolder root "tests"
