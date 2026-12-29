namespace DotElm.Programs

open System
open System.IO
open System.Runtime.InteropServices

/// Finds a program that ships beside the tool: the environment variable overrides; otherwise the one
/// copy in the repository root's tools folder is used (walking up from the running assembly), then the
/// copy a publish places beside the tool, then the bare name on PATH.
module Bundled =
    /// Which of the programs that a package brings a computer runs, as .NET names systems. Windows on ARM, as on a Mac
    /// with an Apple chip, runs those for x64.
    let systemOf (kind: string) (processor: Architecture) =
        if kind = "win" then "win-x64" else $"{kind}-{(string processor).ToLowerInvariant()}"

    let system =
        let kind =
            if OperatingSystem.IsWindows() then "win"
            elif OperatingSystem.IsMacOS() then "osx"
            else "linux"
        systemOf kind RuntimeInformation.OSArchitecture

    let find (overridePath: string option) (folder: string) (file: string) =
        match overridePath with
        | None ->
            let rec inRepo (dir: DirectoryInfo) up =
                if up > 12 || isNull dir then
                    None
                else
                    let candidate = Path.Combine(dir.FullName, "tools", folder, file)
                    if Files.exists candidate then Some candidate else inRepo dir.Parent (up + 1)
            let beside = Path.Combine(AppContext.BaseDirectory, "libraries", folder, file)
            // The build output is a link to another disk here, so the walk from the running
            // assembly misses the repository. The source folder is a compile-time path to it.
            let fromSource =
                Path.Combine(Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../..")), "tools", folder, file)
            match inRepo (DirectoryInfo AppContext.BaseDirectory) 0 with
            | Some found -> found
            | None ->
                if Files.exists fromSource then fromSource
                elif Files.exists beside then beside
                else file
        | Some path -> path
