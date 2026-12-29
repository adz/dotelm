/// `--timings` tells what each step of a command took, and changes nothing else.
module DotElm.Tests.TimingsTests

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open Xunit

let private project = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "answers", "ticket")

let private run (arguments: string list) =
    let start = ProcessStartInfo(Environment.ProcessPath, RedirectStandardOutput = true, RedirectStandardError = true)
    for argument in Path.Combine(AppContext.BaseDirectory, "dotelm.dll") :: arguments do
        start.ArgumentList.Add argument
    use command = Process.Start start
    let problems = command.StandardError.ReadToEndAsync()
    let answer = command.StandardOutput.ReadToEnd()
    command.WaitForExit()
    Assert.True((command.ExitCode = 0), answer + problems.Result)
    answer, problems.Result

let private build (out: string) more =
    let answer, problems = run ([ "build"; "--project"; project; "--out"; out; "--short-paths" ] @ more)
    Assert.Equal("", answer)
    problems, File.ReadAllBytes out

/// How far each step is to the right, its name and its time.
let private stepsIn (told: string) = [
    for line in told.Split('\n', StringSplitOptions.RemoveEmptyEntries) ->
        let found = Regex.Match(line, @"^( *)(\S.*?) +(\d+) ms$")
        Assert.True(found.Success, line)
        found.Groups[1].Length, found.Groups[2].Value, int found.Groups[3].Value
]

[<Fact>]
let ``a build tells what each step took, and makes the same program`` () =
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    let folder = Directory.CreateTempSubdirectory "dotelm-timings"
    try
        let silent, usual = build (Path.Combine(folder.FullName, "usual.dll")) []
        let told, timed = build (Path.Combine(folder.FullName, "timed.dll")) [ "--timings" ]
        Assert.Equal("", silent)
        Assert.Equal<byte array>(usual, timed)
        match stepsIn told with
        | (0, "build", all) :: parts ->
            Assert.All(parts, fun (depth, _, _) -> Assert.Equal(2, depth))
            let names = [ for _, name, _ in parts -> name ]
            // The notices ask the compiler beside the build, so either of the first two can start first.
            Assert.Equal<string list>(
                [ "its .NET code"; "the compiler in Elm (2 times)"; "writing the file" ],
                List.sort names
            )
            Assert.Equal("writing the file", List.last names)
            let time names = parts |> List.sumBy (fun (_, name, time) -> if List.contains name names then time else 0)
            // Each may be rounded up by half a millisecond. These two follow each other, and at most two steps overlap.
            Assert.InRange(time [ "its .NET code"; "writing the file" ], 0, all + 2)
            Assert.InRange(time names, 1, 2 * all + parts.Length)
        | other -> failwith $"{other}"
    finally
        folder.Delete true

[<Fact>]
let ``a check tells how long proofs and tests took`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-timings"
    let write name (text: string) =
        let path = Path.Combine(folder.FullName, name)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, text)
    try
        write "src/Shelf.elm" "module Shelf exposing (more)\n\nmore : Int -> Int\nmore n =\n    max n 1\n"
        write
            "tests/ShelfTests.elm"
            ("module ShelfTests exposing (suite)\n\nimport Expect\nimport Shelf\nimport Test exposing (Test)\n\n"
             + "suite : Test\nsuite =\n    Test.test \"more\" (\\_ -> Expect.equal 1 (Shelf.more 0))\n")
        let _, told = run [ "check"; "--alone"; "--timings"; "--project"; folder.FullName ]
        let names = [ for _, name, _ in stepsIn told -> name ]
        for step in [ "the tests"; "running them"; "their program" ] do
            Assert.Contains(step, names)
        // This project has no rules. Those of a library that it does not use must not cost it a second program.
        Assert.DoesNotContain("the rules", names)
    finally
        folder.Delete true
