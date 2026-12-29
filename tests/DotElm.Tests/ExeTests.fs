/// `dotelm build --as exe`: programs that run where no .NET is. The .NET SDK makes them, so these take a while.
module DotElm.Tests.ExeTests

open System
open System.Diagnostics
open System.IO
open Xunit

/// Runs it with these variables and no others, so that it cannot find a .NET.
let private run folder program (variables: (string * string) list) (arguments: string list) =
    let start = ProcessStartInfo(program, arguments, RedirectStandardOutput = true, RedirectStandardError = true)
    start.WorkingDirectory <- folder
    if program <> Environment.ProcessPath then start.Environment.Clear()
    for name, value in variables do
        start.Environment[name] <- value
    use running = Process.Start start
    let output, errors = running.StandardOutput.ReadToEndAsync(), running.StandardError.ReadToEndAsync()
    if not (running.WaitForExit 240_000) then
        running.Kill true
        failwith $"{program} did not end."
    running.ExitCode, output.Result, errors.Result

let private dotelm folder arguments =
    run folder Environment.ProcessPath [] (Path.Combine(AppContext.BaseDirectory, "dotelm.dll") :: arguments)

let private inFolder (work: string -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-exe-"
    try
        work folder.FullName
    finally
        folder.Delete true

let private succeeds (code: int, output: string, errors: string) = Assert.True((code = 0), output + errors)

[<Theory>]
[<InlineData("--target native", "--target is dotnet or c, not native.")>]
[<InlineData("--as folder", "--as is dll or exe, not folder.")>]
[<InlineData("--aot", "add --as exe")>]
[<InlineData("--target c --as dll", "Leave --as out.")>]
[<InlineData("--target c --aot", "Leave --aot out.")>]
let ``what cannot be made is refused, with what to do`` (options: string, expected: string) =
    inFolder (fun folder ->
        let given = options.Split ' ' |> List.ofArray
        let code, _, errors = dotelm folder ([ "build"; "--project"; "."; "--out"; "x" ] @ given)
        Assert.Equal(2, code)
        Assert.Contains(expected, errors.TrimEnd())
        Assert.False(File.Exists(Path.Combine(folder, "x"))))

let private main =
    """module Main exposing (Settings, main)

import Task exposing (Task)
import Terminal


type alias Settings =
    { times : Int }


main : Settings -> Terminal.Command
main settings =
    Terminal.command
        (Terminal.arguments
            |> Task.andThen (\words -> Terminal.writeLine (String.repeat settings.times (String.concat words)))
            |> Task.map (\_ -> down settings.times)
        )


down : Int -> Int
down number =
    if number == 2 then
        7

    else
        further number


further : Int -> Int
further number =
    if number < -3 then
        Debug.todo "another number"

    else
        1 + down (number - 1)
"""

/// With settings, arguments, an exit code and a fault.
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``a program for the terminal does the same as with run`` (isAot: bool) =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> succeeds
        File.WriteAllText(Path.Combine(folder, "shop", "src", "Main.elm"), main)
        dotelm folder [ "install"; "dotelm/settings"; "--project"; "shop" ] |> succeeds
        // A folder above has no say in how it is made.
        File.WriteAllText(
            Path.Combine(folder, "Directory.Build.props"),
            "<Project><Import Project=\"none\" /></Project>"
        )
        let how = if isAot then [ "--aot" ] else []
        dotelm folder ([ "build"; "--project"; "shop"; "--as"; "exe"; "--out"; "out/shop" ] @ how) |> succeeds
        let shop = Path.Combine(folder, "out", "shop")
        Assert.Equal<string array>([| shop |], Directory.GetFiles(Path.GetDirectoryName shop))
        let given number = run folder shop [ "SETTING_TIMES", number ] [ "é "; "b" ]
        Assert.Equal((7, "é bé b\n", ""), given "2")
        let code, output, errors = given "1"
        Assert.Equal((3, "é b\n"), (code, output))
        Assert.Contains("Main.elm:32:9: F006: expected finished code; found Debug.todo: another number.", errors)
        Assert.Contains("(in Main.further, from Main.down, from Main.further, from Main.down", errors)
        File.WriteAllText(Path.Combine(folder, "out", "settings.json"), """{ "times": 2 }""")
        Assert.Equal((7, "é bé b\n", ""), run folder shop [] [ "é "; "b" ]))

/// Its plant is a library with F# of its own, and it goes on until it is told to stop.
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``a control program with .NET code of its own runs until it is stopped`` (isAot: bool) =
    inFolder (fun folder ->
        dotelm folder [ "new"; "tank"; "--control" ] |> succeeds
        let how = if isAot then [ "--aot" ] else []
        dotelm folder ([ "build"; "--project"; "tank"; "--as"; "exe"; "--out"; "tank.exe" ] @ how) |> succeeds
        let start = ProcessStartInfo(Path.Combine(folder, "tank.exe"), RedirectStandardOutput = true)
        start.WorkingDirectory <- folder
        start.Environment.Clear()
        use running = Process.Start start
        try
            Assert.Equal("level 0, temperature 20: inlet on", running.StandardOutput.ReadLine())
            use stopping = Process.Start("kill", [ "-TERM"; string running.Id ])
            Assert.True(running.WaitForExit 20_000)
            Assert.Equal(143, running.ExitCode)
        finally
            if not running.HasExited then running.Kill())
