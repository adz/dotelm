module DotElm.Tests.ReplacingTests

open System
open System.Diagnostics
open System.IO
open DotElm.Cli
open Xunit

let private untidy =
    "module Long exposing (..)\n\n\n" + String.Join("\n\n\n", [ for n in 1..3000 -> $"v{n} : Int\nv{n} =  {n}" ]) + "\n"

let private inFolder (work: string -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-replacing-"
    try
        work folder.FullName
    finally
        folder.Delete true

/// Runs dotelm where no file may grow beyond this many kilobytes, which stops a write halfway as a full disk does.
let private limited kilobytes arguments =
    let start = ProcessStartInfo("bash", RedirectStandardOutput = true, RedirectStandardError = true)
    // The runtime itself makes a large file unless this is off.
    start.Environment["DOTNET_EnableWriteXorExecute"] <- "0"
    let tool = Path.Combine(AppContext.BaseDirectory, "dotelm.dll")
    [ "-c"; $"trap '' XFSZ; ulimit -f {kilobytes}; exec \"$@\""; "bash"; Environment.ProcessPath; tool ] @ arguments
    |> List.iter start.ArgumentList.Add
    use running = Process.Start start
    let output, errors = running.StandardOutput.ReadToEndAsync(), running.StandardError.ReadToEndAsync()
    if not (running.WaitForExit 60_000) then
        running.Kill true
        failwith "dotelm did not end."
    running.ExitCode, output.Result + errors.Result

/// Converted, each of these conditions gets a few characters more.
let private conditions =
    "module Long exposing (..)\n\n\n"
    + String.Join("\n\n\n", [ for n in 1..3000 -> $"f{n} x =\n    requires x > {n}\n    x" ])
    + "\n"

[<Theory>]
[<InlineData("format")>]
[<InlineData("convert")>]
let ``a source file is kept when the new one cannot be written`` command =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "Long.elm")
        let source = if command = "format" then untidy else conditions
        File.WriteAllText(path, source)
        let options = if command = "format" then [] else [ "--to-comments" ]
        // The compiler reads the text from a file of its own, which has to fit when it is the converted one that must
        // not.
        let kilobytes = if command = "format" then 40 else source.Length / 1024 + 4
        let code, said = limited kilobytes ([ command ] @ options @ [ path ])
        Assert.True(File.Exists path, "The source file is gone. " + said)
        Assert.True((File.ReadAllText path = source), "The source file has changed. " + said)
        Assert.NotEqual(0, code)
        Assert.Contains("Long.elm", said)
        Assert.DoesNotContain("Unhandled", said)
        Assert.Equal(1, Directory.GetFileSystemEntries(folder).Length))

[<Fact>]
let ``formatting a linked file changes the file, and keeps the link and who may use it`` () =
    inFolder (fun folder ->
        let real, link = Path.Combine(folder, "Real.elm"), Path.Combine(folder, "Link.elm")
        File.WriteAllText(real, "module Long exposing (..)\n\n\nv =  1\n")
        let mode = UnixFileMode.UserRead ||| UnixFileMode.UserWrite ||| UnixFileMode.UserExecute
        File.SetUnixFileMode(real, mode)
        File.CreateSymbolicLink(link, "Real.elm") |> ignore
        match Format.formatFiles ((TestSurroundings.current ()).Formatter) folder false [ "Link.elm" ] |> Host.get with
        | [ outcome ] -> Assert.True(outcome.Changed)
        | other -> failwith $"{other}"
        Assert.Equal("Real.elm", FileInfo(link).LinkTarget)
        Assert.Contains("v =\n    1", File.ReadAllText real)
        Assert.Equal(mode, File.GetUnixFileMode real))
