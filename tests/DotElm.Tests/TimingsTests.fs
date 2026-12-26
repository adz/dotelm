/// `--timings` tells what each step of a command took, and changes nothing else.
module DotElm.Tests.TimingsTests

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open Xunit

let private project = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "answers", "ticket")

let private build (out: string) more =
    let start = ProcessStartInfo(Environment.ProcessPath, RedirectStandardOutput = true, RedirectStandardError = true)
    let arguments = [ "build"; "--project"; project; "--out"; out; "--short-paths" ]
    for argument in Path.Combine(AppContext.BaseDirectory, "dotelm.dll") :: arguments @ more do
        start.ArgumentList.Add argument
    use command = Process.Start start
    let problems = command.StandardError.ReadToEndAsync()
    let answer = command.StandardOutput.ReadToEnd()
    command.WaitForExit()
    Assert.Equal((0, ""), (command.ExitCode, answer))
    problems.Result, File.ReadAllBytes out

[<Fact>]
let ``a build tells what each step took, and makes the same program`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-timings"
    try
        let silent, usual = build (Path.Combine(folder.FullName, "usual.dll")) []
        let told, timed = build (Path.Combine(folder.FullName, "timed.dll")) [ "--timings" ]
        Assert.Equal("", silent)
        Assert.Equal<byte array>(usual, timed)
        let steps = [
            for line in told.Split('\n', StringSplitOptions.RemoveEmptyEntries) ->
                let found = Regex.Match(line, @"^( *)(\S.*?) +(\d+) ms$")
                Assert.True(found.Success, line)
                found.Groups[1].Length, found.Groups[2].Value, int found.Groups[3].Value
        ]
        match steps with
        | (0, "build", all) :: parts ->
            Assert.All(parts, fun (depth, _, _) -> Assert.Equal(2, depth))
            let names = [ for _, name, _ in parts -> name ]
            // Whether the quick compiler has been made depends on the tests that ran before.
            Assert.Contains(names.Head, [ "loading the libraries"; "the compiler in Elm" ])
            Assert.Contains(List.last names, [ "writing .NET code"; "writing the file" ])
            // Each may be rounded up by half a millisecond.
            Assert.InRange(parts |> List.sumBy (fun (_, _, time) -> time), 1, all + parts.Length)
        | other -> failwith $"{other}"
    finally
        folder.Delete true
