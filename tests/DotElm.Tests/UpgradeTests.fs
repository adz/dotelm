/// `dotelm upgrade`: which release is newer, and what takes the place of what.
module DotElm.Tests.UpgradeTests

open System
open System.Diagnostics
open System.IO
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
    match Upgrade.release told with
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
    match Upgrade.release (told.Replace(part, instead)) with
    | Ok _ -> failwith "It was taken."
    | Error problem -> Assert.Contains(reason, problem)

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
