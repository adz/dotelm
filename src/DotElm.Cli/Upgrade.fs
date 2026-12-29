/// `dotelm upgrade`: puts the newest package in place of the folder that this tool runs from.
module DotElm.Cli.Upgrade

open System
open System.IO
open System.Reflection
open System.Security.Cryptography
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Programs

/// A package that can be downloaded.
type Release = {
    Version: Version
    Address: string
    /// The SHA-256 of the file, in small hexadecimal digits.
    Checksum: string
}

/// The newest release, as GitHub tells it.
[<Literal>]
let Newest = "https://api.github.com/repos/adz/dotelm/releases/latest"

/// What the package for this computer is called. The scripts that make them say the same.
let package = $"dotelm-{Bundled.system}" + (if OperatingSystem.IsWindows() then ".zip" else ".tar.gz")

/// The version of this tool, and the commit that a package was made from.
let current, private commit =
    let told = Assembly.GetExecutingAssembly().GetCustomAttribute<AssemblyInformationalVersionAttribute>()
    match told.InformationalVersion.Split '+' with
    | [| version; commit |] -> Version.Parse version, Some(commit.Substring(0, min 9 commit.Length))
    | parts -> Version.Parse parts[0], None

/// `dotelm 0.1.0 (fda92821a) on .NET 10.0.4`
let version =
    let from = commit |> Option.map (fun commit -> $" ({commit})") |> Option.defaultValue ""
    $"dotelm {current}{from} on .NET {Environment.Version}"

/// Reads what GitHub says about a release, and where this package of it is.
let release (package: string) (told: string) : Result<Release, string> =
    try
        use document = JsonDocument.Parse told
        let root = document.RootElement
        let tag = root.GetProperty("tag_name").GetString()
        let file =
            root.GetProperty("assets").EnumerateArray()
            |> Seq.tryFind (fun asset -> asset.GetProperty("name").GetString() = package)
        match Version.TryParse(tag.TrimStart 'v'), file with
        | (false, _), _ -> Error $"The newest release has the name {tag}, which is no version."
        | _, None -> Error $"Release {tag} has no {package}."
        | (true, version), Some file ->
            match file.GetProperty("digest").GetString() with
            | null -> Error $"Release {tag} has no checksum, so its package is not used."
            | digest ->
                Ok {
                    Version = version
                    Address = file.GetProperty("browser_download_url").GetString()
                    Checksum = digest.Replace("sha256:", "")
                }
    with
    | :? JsonException
    | :? InvalidOperationException
    | :? Collections.Generic.KeyNotFoundException -> Error "GitHub's answer about the newest release cannot be read."

let private reason (problem: Tools.Problem) =
    match problem with
    | Tools.Problem.NotStarted reason
    | Tools.Problem.Refused reason
    | Tools.Problem.Interrupted reason -> reason.TrimEnd()

let private curl (arguments: string list) =
    Tools.run "curl" ("--fail" :: "--silent" :: "--show-error" :: "--location" :: arguments) "." ""
    |> Flow.map Text.Encoding.UTF8.GetString
    |> Flow.mapError (fun problem ->
        match reason problem with
        | said when said.Contains "error: 404" -> "There is no release of dotelm to download."
        | said -> $"The download failed: {said}")

let private remove folder = flow {
    let! there = FileSystem.directoryExists folder
    if there then do! FileSystem.deleteDirectory folder true
}

/// Moves a folder file by file. Windows does not rename a folder in which a program runs, but it does rename the files.
let internal moveFiles (from: string) (into: string) : Flow<#IHasFileSystem, FileSystemError, unit> = flow {
    let! files = FileSystem.getFiles from "*" SearchOption.AllDirectories
    do!
        files
        |> List.ofSeq
        |> Flow.traverse (fun file -> flow {
            let target = Path.Combine(into, Path.GetRelativePath(from, file))
            do! FileSystem.createDirectory (Path.GetDirectoryName target)
            do! FileSystem.moveFile file target true
        })
        |> Flow.map ignore
}

let private isWindows = OperatingSystem.IsWindows()

let private move from into = if isWindows then moveFiles from into else FileSystem.moveDirectory from into

/// Unpacks a package beside this folder, tries it, and lets it take the folder's place. Gives what the new one says of
/// itself. Until then the old one is whole, and when the last step fails it comes back.
let place (folder: string) (package: string) : Flow<Host, string, string> =
    let folder = Path.TrimEndingDirectorySeparator folder
    // The names that scripts/install.sh uses too.
    let fresh, old = folder + ".new", folder + ".old"
    let unpacked = Path.Combine(fresh, "dotelm")
    let changing (work: Flow<Host, FileSystemError, unit>) =
        work |> Flow.mapError (fun problem -> $"{folder} is as it was, because it cannot be replaced: {problem}")
    flow {
        do! remove fresh |> changing
        do! FileSystem.createDirectory fresh |> changing
        do!
            // That of Windows reads a zip file too.
            Tools.run "tar" [ "-xf"; Path.GetFullPath package; "-C"; fresh ] fresh ""
            |> Flow.map ignore
            |> Flow.mapError (fun problem -> $"{package} cannot be unpacked: {reason problem}")
        let! said =
            Tools.run (Path.Combine(unpacked, (if isWindows then "dotelm.exe" else "dotelm"))) [ "--version" ] fresh ""
            |> Flow.mapError (fun problem -> $"The new dotelm does not run here: {reason problem}")
        do! remove old |> changing
        let back problem = move old folder |> Flow.bind (fun () -> Flow.fail problem)
        // File by file it can stop halfway.
        do! (if isWindows then move folder old |> Flow.recover back else move folder old) |> changing
        do! move unpacked folder |> Flow.recover back |> changing
        // Windows keeps the files of this program until it ends. The next upgrade removes them.
        do! (if isWindows then remove old |> Flow.recover (fun _ -> Flow.succeed ()) else remove old) |> changing
        do! remove fresh |> changing
        return (Text.Encoding.UTF8.GetString said).Trim()
    }

/// Downloads the newest release when it is newer than this tool.
let private newest (folder: string) : Flow<Host, string, string> = flow {
    let! told = curl [ Newest ]
    let! release = release package told |> Flow.fromResult
    if release.Version <= current then
        return $"dotelm {current} is the newest."
    else
        Say.line $"Downloading dotelm {release.Version}."
        let! downloads = Files.temporaryDirectory "dotelm-upgrade-" |> Flow.mapError string
        let file = Path.Combine(downloads, package)
        do! curl [ "--output"; file; release.Address ] |> Flow.map ignore
        let! bytes = FileSystem.readAllBytes file |> Flow.mapError string
        if Convert.ToHexStringLower(SHA256.HashData bytes) <> release.Checksum then
            return! Flow.fail "The downloaded package is damaged: its checksum is another one. Nothing has changed."
        else
            let! said = place folder file
            return $"This is {said} now."
}

let run (arguments: string list) : int =
    let folder = Path.TrimEndingDirectorySeparator AppContext.BaseDirectory
    let work =
        match arguments with
        // NuGet writes this file, and it alone may change what is there.
        | _ when Files.exists (Path.Combine(folder, "DotnetToolSettings.xml")) ->
            Flow.fail "This dotelm is a .NET tool. `dotnet tool update dotelm` puts a newer one in its place."
        // Only a package knows its commit. The folder of any other tool belongs to whoever builds it.
        | []
        | [ "--from"; _ ] when commit.IsNone ->
            Flow.fail "This dotelm was not installed from a package. scripts/install.sh in its repository installs one."
        | [] -> newest folder
        | [ "--from"; file ] -> place folder file |> Flow.map (fun said -> $"This is {said} now.")
        | _ -> Flow.fail "dotelm upgrade [--from FILE]"
    match work |> Flow.scoped |> Host.run with
    | Ok said ->
        Say.line said
        0
    | Error problem ->
        Say.asideLine problem
        if problem.StartsWith "dotelm upgrade" then 2 else 1
