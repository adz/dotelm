/// `dotelm build --as exe`: programs that run where no .NET is. The .NET SDK makes them, so these take a while.
[<DotElm.Tests.SideBySide>]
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
        dotelm folder [ "new"; "tank"; "--template"; "control_example" ] |> succeeds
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

/// A C# or F# program with .NET 8 inside, that calls `Shop.dll` with the libraries of the tool.
let private caller (sources: string) =
    let references =
        [ "DotElm.Core"; "DotElm.Runtime"; "DotElm.Tasks"; "Axial"; "FSharp.Core" ]
        |> List.map (fun name ->
            let path = Path.Combine(AppContext.BaseDirectory, name + ".dll")
            $"""<Reference Include="{name}" HintPath="{path}" />""")
        |> String.concat "\n    "
    $"""<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net8.0</TargetFramework>
    <RuntimeIdentifier>{Runtime.InteropServices.RuntimeInformation.RuntimeIdentifier}</RuntimeIdentifier>
    <SelfContained>true</SelfContained>
    <InvariantGlobalization>true</InvariantGlobalization>
    <TreatWarningsAsErrors>true</TreatWarningsAsErrors>
    <DisableImplicitFSharpCoreReference>true</DisableImplicitFSharpCoreReference>
  </PropertyGroup>
  <ItemGroup>
    {sources}
    <Reference Include="Shop" HintPath="Shop.dll" />
    {references}
  </ItemGroup>
</Project>
"""

let private told =
    """module Told exposing (Reading, said, twice, waited)

import Dict
import Json.Encode as Encode
import Task exposing (Task)


type alias Reading =
    { level : Int, new : Bool, name : String }


twice : Reading -> Reading
twice reading =
    { reading | level = reading.level * 2 }


said : Int -> String
said number =
    Encode.object [ ( "z", Encode.int number ), ( "a", Encode.dict identity Encode.float (Dict.singleton "half" 0.5) ) ]
        |> Encode.encode 0


waited : Int -> Task String Int
waited number =
    Task.succeed (number * 2)
"""

let private program =
    """System.Console.WriteLine($"{System.Environment.Version.Major} {Told.said(3)}");
var waited = await DotElm.Core.Work.Run(Told.waited(21), DotElm.Services.None);
System.Console.WriteLine(((DotElm.Core.Result<string, long>.Ok)waited).Item0);
Told.Reading twice = Told.twice(new Told.Reading { level = 4, @new = true, name = "tank" });
System.Console.WriteLine($"{twice.level} {twice.@new}");
var json = System.Text.Json.JsonSerializer.Serialize(twice);
System.Console.WriteLine(json);
var read = System.Text.Json.JsonSerializer.Deserialize<Told.Reading>(json)!;
System.Console.WriteLine($"{read.level} {read.@new} {read.name}");
try
{
    System.Text.Json.JsonSerializer.Deserialize<Told.Reading>("{\"level\":8,\"new\":true}");
}
catch (System.Text.Json.JsonException refused)
{
    System.Console.WriteLine(refused.Message.Contains("name"));
}
"""

/// A folder with `Shop.dll` beside a caller. Gives what writes a file there, and what builds the caller.
let private withCaller work =
    inFolder (fun folder ->
        let write (name: string) (text: string) =
            let path = Path.Combine(folder, name)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        dotelm folder [ "new"; "shop" ] |> succeeds
        dotelm folder [ "install"; "elm/json"; "--project"; "shop" ] |> succeeds
        // It uses the terminal, which this caller has not.
        File.Delete(Path.Combine(folder, "shop", "src", "Main.elm"))
        write "shop/src/Told.elm" told
        dotelm folder [ "build"; "--project"; "shop"; "--out"; "caller/Shop.dll"; "--name"; "Shop" ] |> succeeds
        let build () = run folder Environment.ProcessPath [] [ "build"; "caller"; "-o"; "out"; "-nologo"; "-v"; "q" ]
        work folder write build)

/// A caller can be on an older .NET than the tool. This one has .NET 8 inside, so it runs on nothing newer.
[<Fact>]
let ``C# on NET 8 calls Elm, with the libraries of the tool`` () =
    withCaller (fun folder write build ->
        write "caller/Caller.csproj" (caller "")
        write "caller/Program.cs" program
        build () |> succeeds
        let code, output, errors = run folder (Path.Combine(folder, "out", "Caller")) [] []
        succeeds (code, output, errors)
        Assert.Equal(
            "8 {\"z\":3,\"a\":{\"half\":0.5}}\n42\n8 True\n"
            + "{\"level\":8,\"name\":\"tank\",\"new\":true}\n8 True tank\nTrue\n",
            output
        )
        write
            "caller/Program.cs"
            "System.Console.WriteLine(Told.twice(new Told.Reading { @new = true, name = \"tank\" }).level);"
        let code, output, _ = build ()
        Assert.NotEqual(0, code)
        Assert.Contains("error CS9035: Required member 'Told.Reading.level' must be set", output))

[<Fact>]
let ``F# names every field of a record, and cannot forget one`` () =
    withCaller (fun folder write build ->
        write "caller/Caller.fsproj" (caller "<Compile Include=\"Program.fs\" />")
        let builtWith given =
            write "caller/Program.fs" $"printfn \"%%d\" (Told.twice (Told.Reading({given}))).level"
            build ()
        builtWith "level = 4L, ``new`` = true, name = \"tank\"" |> succeeds
        let code, output, errors = run folder (Path.Combine(folder, "out", "Caller")) [] []
        succeeds (code, output, errors)
        Assert.Equal("8\n", output)
        let code, output, _ = builtWith "level = 4L, ``new`` = true"
        Assert.NotEqual(0, code)
        Assert.Contains("error FS3545", output))
