/// `dotelm upgrade`: which release is newer, and what takes the place of what.
module DotElm.Tests.UpgradeTests

open System
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices
open DotElm.Cli
open Xunit

let private inFolder (work: string -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-upgrade-"
    try
        work folder.FullName
    finally
        folder.Delete true

let private told =
    """{ "tag_name": "v0.2.0", "assets": [
        { "name": "notes.txt", "digest": "sha256:00", "browser_download_url": "https://example.org/notes.txt" },
        { "name": "dotelm-linux-x64.tar.gz", "digest": "sha256:ab12",
          "browser_download_url": "https://example.org/dotelm.tar.gz" } ] }"""

[<Fact>]
let ``the newest release is read from what GitHub says`` () =
    match Upgrade.release "dotelm-linux-x64.tar.gz" told with
    | Ok release ->
        Assert.Equal(Version(0, 2, 0), release.Version)
        Assert.Equal("https://example.org/dotelm.tar.gz", release.Address)
        Assert.Equal("ab12", release.Checksum)
    | Error problem -> failwith problem

[<Theory>]
[<InlineData("v0.2.0", "tomorrow", "no version")>]
[<InlineData("dotelm-linux-x64", "dotelm-windows", "Release v0.2.0 has no dotelm-linux-x64.tar.gz.")>]
[<InlineData("\"sha256:ab12\"", "null", "has no checksum")>]
[<InlineData("tag_name", "name", "cannot be read")>]
[<InlineData("{ \"tag_name\"", "<html>", "cannot be read")>]
let ``a release that cannot be used is refused, with the reason`` (part: string) (instead: string) (reason: string) =
    match Upgrade.release "dotelm-linux-x64.tar.gz" (told.Replace(part, instead)) with
    | Ok _ -> failwith "It was taken."
    | Error problem -> Assert.Contains(reason, problem)

/// A release that lacks the package for this computer must not give it that of another.
[<Fact>]
let ``each kind of computer takes its own package`` () =
    let arm =
        told.Replace("notes.txt\", \"digest\": \"sha256:00", "dotelm-linux-arm64.tar.gz\", \"digest\": \"sha256:cd34")
    Assert.Equal(Ok "cd34", Upgrade.release "dotelm-linux-arm64.tar.gz" arm |> Result.map _.Checksum)
    match Upgrade.release "dotelm-win-x64.zip" arm with
    | Ok _ -> failwith "It took another one."
    | Error problem -> Assert.Contains("has no dotelm-win-x64.zip", problem)

/// Someone with a Mac can have Windows for ARM on it.
[<Theory>]
[<InlineData("win", Architecture.X64, "win-x64")>]
[<InlineData("win", Architecture.Arm64, "win-x64")>]
[<InlineData("linux", Architecture.X64, "linux-x64")>]
[<InlineData("linux", Architecture.Arm64, "linux-arm64")>]
[<InlineData("osx", Architecture.Arm64, "osx-arm64")>]
let ``a computer takes the programs that it can run`` kind processor expected =
    Assert.Equal(expected, DotElm.Programs.Bundled.systemOf kind processor)

/// Windows wants it this way, and the workflow Release upgrades there. Here it shows that nothing is lost.
[<Fact>]
let ``a folder is moved file by file`` () =
    inFolder (fun folder ->
        let from, into = Path.Combine(folder, "from"), Path.Combine(folder, "into")
        Directory.CreateDirectory(Path.Combine(from, "deep/deeper")) |> ignore
        File.WriteAllText(Path.Combine(from, "one"), "1")
        File.WriteAllText(Path.Combine(from, "deep/deeper/two"), "2")
        Assert.Equal(Ok(), Upgrade.moveFiles from into |> Host.run)
        Assert.Equal("1", File.ReadAllText(Path.Combine(into, "one")))
        Assert.Equal("2", File.ReadAllText(Path.Combine(into, "deep/deeper/two")))
        Assert.Empty(Directory.GetFiles(from, "*", SearchOption.AllDirectories)))

/// The folder of a tool that was built here is not ours to replace.
[<Fact>]
let ``only a package replaces itself`` () =
    Assert.DoesNotContain("(", Upgrade.version)
    Assert.Equal(1, Upgrade.run [ "--from"; "nothing.tar.gz" ])
    Assert.Equal(1, Upgrade.run [])

/// A folder with a `dotelm` that only says this, or a package of one.
let private write (folder: string) (script: string) =
    let folder = Directory.CreateDirectory(Path.Combine(folder, "dotelm")).FullName
    let program = Path.Combine(folder, "dotelm")
    File.WriteAllText(program, "#!/bin/sh\n" + script + "\n")
    File.SetUnixFileMode(program, File.GetUnixFileMode program ||| UnixFileMode.UserExecute)
    folder

let private packed (folder: string) script =
    write folder script |> ignore
    let package = Path.Combine(folder, "package.tar.gz")
    use packing = Process.Start("tar", [ "-czf"; package; "-C"; folder; "dotelm" ])
    packing.WaitForExit()
    package

let private said (folder: string) = File.ReadAllText(Path.Combine(folder, "dotelm"))

[<Fact>]
let ``the new package takes the place of the old one, and nothing else stays`` () =
    inFolder (fun folder ->
        let installed = write (Path.Combine(folder, "share")) "echo old"
        File.WriteAllText(Path.Combine(installed, "only-old"), "")
        let package = packed (Path.Combine(folder, "new")) "echo dotelm 0.2.0"
        Assert.Equal(Ok "dotelm 0.2.0", Upgrade.place (installed + "/") package |> Host.run)
        Assert.Contains("0.2.0", said installed)
        Assert.False(File.Exists(Path.Combine(installed, "only-old")))
        Assert.Equal<string>([| installed |], Directory.GetFileSystemEntries(Path.Combine(folder, "share"))))

[<Theory>]
[<InlineData("echo no .NET here >&2; exit 2", "The new dotelm does not run here: no .NET here")>]
[<InlineData(null, "cannot be unpacked")>]
let ``the old one stays when the new one does not run`` (script: string) (reason: string) =
    inFolder (fun folder ->
        let installed = write (Path.Combine(folder, "share")) "echo old"
        let package =
            if isNull script then
                let file = Path.Combine(folder, "text.tar.gz")
                File.WriteAllText(file, "This is no package.")
                file
            else
                packed (Path.Combine(folder, "new")) script
        match Upgrade.place installed package |> Host.run with
        | Ok _ -> failwith "It was taken."
        | Error problem -> Assert.Contains(reason, problem)
        Assert.Contains("echo old", said installed))

[<Fact>]
let ``a folder that may not be changed stays as it is`` () =
    inFolder (fun folder ->
        let share = Path.Combine(folder, "share")
        let installed = write share "echo old"
        let package = packed (Path.Combine(folder, "new")) "echo dotelm 0.2.0"
        let mode = File.GetUnixFileMode share
        File.SetUnixFileMode(share, UnixFileMode.UserRead ||| UnixFileMode.UserExecute)
        try
            match Upgrade.place installed package |> Host.run with
            | Ok _ -> failwith "It was taken."
            | Error problem -> Assert.Contains($"{installed} is as it was", problem)
            Assert.Contains("echo old", said installed)
        finally
            File.SetUnixFileMode(share, mode))
