namespace Termacy.Elm.Compiler

open System
open System.IO

/// Finds a program that ships beside the tool: the environment variable overrides; otherwise the one
/// copy in the repository root's tools folder is used (walking up from the running assembly), then the
/// copy a publish places beside the tool, then the bare name on PATH.
module Bundled =
    let find (environmentVariable: string) (folder: string) (file: string) =
        match Environment.GetEnvironmentVariable environmentVariable with
        | null | "" ->
            let rec inRepo (dir: DirectoryInfo) up =
                if up > 12 || isNull dir then None
                else
                    let candidate = Path.Combine(dir.FullName, "tools", folder, file)
                    if File.Exists candidate then Some candidate else inRepo dir.Parent (up + 1)
            let beside = Path.Combine(AppContext.BaseDirectory, "libraries", folder, file)
            match inRepo (DirectoryInfo AppContext.BaseDirectory) 0 with
            | Some found -> found
            | None -> if File.Exists beside then beside else file
        | path -> path
