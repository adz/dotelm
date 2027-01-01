/// Tests that call the tool's entry point and read what it prints: they replace the process's console, so they run
/// alone.
[<Xunit.Collection("serial")>]
module DotElm.Tests.CliOutputTests

open System
open System.IO
open DotElm.Cli
open DotElm.Tests.VerificationTests
open Xunit

[<Fact>]
let ``the CLI proves a src update whose command is opaque`` () =
    let folder = IO.Directory.CreateTempSubdirectory("dotelm-checks-")
    let previous = Console.Out
    use output = new IO.StringWriter()
    try
        IO.Directory.CreateDirectory(IO.Path.Combine(folder.FullName, "src")) |> ignore
        IO.Directory.CreateDirectory(IO.Path.Combine(folder.FullName, "checks")) |> ignore
        IO.File.WriteAllText(
            IO.Path.Combine(folder.FullName, "src/Counter.elm"),
            ("module Counter exposing (Model(..), Msg(..), update)\n\n"
             + "import Platform.Cmd exposing (Cmd)\n\n"
             + "type Model = Model Int\n"
             + "type Msg = Increment | Decrement\n\n"
             + "update : Msg -> Model -> ( Model, Cmd Msg )\n"
             + "update msg model =\n"
             + "    case msg of\n"
             + "        Increment -> ( model, Cmd.none )\n"
             + "        Decrement -> ( model, Cmd.none )\n")
        )
        IO.File.WriteAllText(
            IO.Path.Combine(folder.FullName, "checks/CounterChecks.elm"),
            ("module CounterChecks exposing (step, commandSelf)\n\n"
             + "import Counter exposing (Model(..), Msg(..), update)\n\n"
             + "step : Msg -> Model -> Bool\nstep msg model = Tuple.first (update msg model) == model\n\n"
             + "commandSelf : Msg -> Model -> Bool\ncommandSelf msg model =\n"
             + "    let\n"
             + "        ( _, cmd ) = update msg model\n"
             + "    in\n"
             + "    cmd == cmd\n")
        )
        Console.SetOut output
        let code = DotElm.Cli.Program.main [| "prove"; "--project"; folder.FullName; "--format"; "json" |]
        Assert.Equal(0, code)
        use json = System.Text.Json.JsonDocument.Parse(output.ToString())
        let codes =
            json.RootElement.GetProperty("diagnostics").EnumerateArray()
            |> Seq.map (fun d -> d.GetProperty("code").GetString())
            |> Seq.toList
        Assert.Equal<string list>([ "Q001"; "Q001" ], codes)
    finally
        Console.SetOut previous
        IO.Directory.Delete(folder.FullName, true)

[<Fact>]
let ``the CLI discovers check folders and writes diagnostic JSON`` () =
    let folder = IO.Directory.CreateTempSubdirectory("dotelm-checks-")
    let previous = Console.Out
    use output = new IO.StringWriter()
    try
        IO.Directory.CreateDirectory(IO.Path.Combine(folder.FullName, "checks")) |> ignore
        IO.File.WriteAllText(
            IO.Path.Combine(folder.FullName, "checks/Property.elm"),
            "module Property exposing (p)\np : Int -> Bool\np n = n == n"
        )
        Console.SetOut output
        let code = DotElm.Cli.Program.main [| "prove"; "--project"; folder.FullName; "--format"; "json" |]
        Assert.Equal(0, code)
        use json = System.Text.Json.JsonDocument.Parse(output.ToString())
        let diagnostic = json.RootElement.GetProperty("diagnostics")[0]
        // The property uses no function from src/, so it is proved but says nothing about the code.
        Assert.Equal("Q007", diagnostic.GetProperty("code").GetString())
        Assert.Equal("checks/Property.elm", diagnostic.GetProperty("path").GetString())
        Assert.Contains("proved", diagnostic.GetProperty("found").GetString())
        Assert.False(String.IsNullOrWhiteSpace(diagnostic.GetProperty("hint").GetString()))
    finally
        Console.SetOut previous
        IO.Directory.Delete(folder.FullName, true)

/// `build --out` makes the folders the output goes in, as `elm make` and `dotnet build` do, rather than failing.
[<Fact>]
let ``a build makes the folder its output goes in`` () =
    let folder = IO.Directory.CreateTempSubdirectory("dotelm-out-")
    try
        IO.Directory.CreateDirectory(IO.Path.Combine(folder.FullName, "src")) |> ignore
        IO.File.WriteAllText(
            IO.Path.Combine(folder.FullName, "elm.json"),
            """{"type": "application", "source-directories": ["src"], "elm-version": "0.19.1", """
            + """"dependencies": {"direct": {"elm/core": "1.0.5"}, "indirect": {}}, """
            + """"test-dependencies": {"direct": {}, "indirect": {}}}"""
        )
        IO.File.WriteAllText(
            IO.Path.Combine(folder.FullName, "src/Shelf.elm"),
            "module Shelf exposing (count)\n\ncount : Int -> Int\ncount n =\n    n + 1\n"
        )
        let out = IO.Path.Combine(folder.FullName, "not", "yet", "Shelf.dll")
        let code = DotElm.Cli.Program.main [| "build"; "--project"; folder.FullName; "--out"; out |]
        Assert.Equal(0, code)
        Assert.True(IO.File.Exists out)
    finally
        IO.Directory.Delete(folder.FullName, true)

let private sourceProject (source: string) action =
    let directory = Directory.CreateTempSubdirectory "dotelm-inline-"
    try
        Directory.CreateDirectory(Path.Combine(directory.FullName, "src")) |> ignore
        let name = source.Substring(0, source.IndexOf " exposing").Split(' ') |> Array.last
        File.WriteAllText(Path.Combine(directory.FullName, $"src/{name}.elm"), source)
        action directory.FullName
    finally
        directory.Delete true

let private foreignLibrary source action =
    sourceProject source (fun folder ->
        File.WriteAllText(
            Path.Combine(folder, "elm.json"),
            """
            {"type":"package","name":"demo/inline","version":"1.0.0","summary":"Example bindings",
             "license":"MIT","exposed-modules":["Spec"],"elm-version":"0.19.0 <= v < 0.20.0",
             "dependencies":{"elm/core":"1.0.0 <= v < 2.0.0"},"test-dependencies":{}}
            """
        )
        action folder)

[<Fact>]
let ``one Elm function calls a .NET overload and reports its purity claim`` () =
    foreignLibrary """module Spec exposing (answer)

import dotnet System.Math as Math

type alias Number = Float

larger : Number -> Number -> Number
larger =
    pure
    dotnet Math.Max

unused : Float -> Float
unused =
    pure
    dotnet Math.Sqrt

answer : Float
answer =
    larger 1.25 2.75
    """ (fun folder ->
        let out = Path.Combine(folder, "Spec.dll")
        let code, _, errors = invoke [ "build"; "--project"; folder; "--out"; out ]
        Assert.True((code = 0), errors)
        let loaded = DotElm.Tests.Generated.Running(File.ReadAllBytes out)
        loaded.Start()
        Assert.Equal(2.75, loaded.Value("Spec", "answer") |> fst |> unbox<float>)
        loaded.Context.Unload()
        let code, effects, errors = invoke [ "effects"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 0), errors)
        Assert.Contains("\"kind\":\"pure\"", effects)
        Assert.Contains("Spec.larger", effects)
        // dotelm's own packages say pure too, but this program has nothing of them.
        Assert.DoesNotContain("Terminal", effects)
        Assert.Contains("Spec.unused", effects))

/// The types of a library, and the .NET code that says what they are.
let private boundary folder name types code =
    let write name (text: string) = File.WriteAllText(Path.Combine(folder, name), text)
    let names = String.concat ", " types
    let declared = types |> List.map (fun name -> $"type {name}\n") |> String.concat ""
    write "src/Boundary.elm" $"foreign module Boundary exposing ({names})\n\n{declared}"
    write
        $"{name}.csproj"
        """<Project Sdk="Microsoft.NET.Sdk">
    <PropertyGroup><TargetFramework>net10.0</TargetFramework><Nullable>enable</Nullable></PropertyGroup>
</Project>"""
    write $"{name}.cs" code

let private opaqueBoundary folder =
    boundary
        folder
        "Fixture"
        [ "DotnetError"; "Token" ]
        """using DotElm;
[assembly: ElmPackage("demo/inline@1.0.0")]
[assembly: ElmTypeIs("Boundary.DotnetError", typeof(DotElm.Core.Failure))]
[assembly: ElmTypeIs("Boundary.Token", typeof(Fixture.Token))]
namespace Fixture;
public sealed class Token(long value) {
    public string? Label => value == 0 ? null : "present";
    public static long Members() => typeof(Token).GetMethods().LongLength;
}
    """

[<Fact>]
let ``.NET constructors and receivers keep nullable values and task errors`` () =
    foreignLibrary """module Spec exposing (nullable, failed)

import Boundary exposing (DotnetError, Token)
import Task exposing (Task)

token : Int -> Token
token =
    pure
    dotnet new Fixture.Token

label : Token -> Maybe String
label =
    pure
    dotnet Fixture.Token.Label

parse : String -> Task DotnetError Int
parse =
    dotnet System.Int64.Parse

unknown : Int
unknown =
    pure "The members of a class are always the same"
    dotnet Fixture.Token.Members

nullable : Maybe String
nullable =
    label (token 0)

failed : Task DotnetError Int
failed =
    parse "not an integer"
    """ (fun folder ->
        opaqueBoundary folder
        let out = Path.Combine(folder, "Spec.dll")
        let code, output, errors = invoke [ "build"; "--project"; folder; "--out"; out ]
        Assert.True((code = 0), output + errors)
        Assert.DoesNotContain("B003", errors)
        let loaded = DotElm.Tests.Generated.Running(File.ReadAllBytes out)
        try
            loaded.Start()
            Assert.Equal("Nothing", loaded.Show("Spec", "nullable"))
            let task = loaded.Value("Spec", "failed") |> fst |> unbox<DotElm.Core.Task<DotElm.Core.Failure, int64>>
            let outcome = DotElm.Core.Work.Run(task, DotElm.Services.None).GetAwaiter().GetResult()
            let failure = Assert.IsType<DotElm.Core.Result<DotElm.Core.Failure, int64>.Err>(outcome)
            Assert.Equal("System.FormatException", failure.Item0.Name)
        finally
            loaded.Context.Unload())

/// The way that most use it: a program names the folder of the library, and the command stands in the program's.
[<Fact>]
let ``a program calls a library with .NET lines, at paths from where the command runs`` () =
    foreignLibrary """module Spec exposing (Version, later, version)

import Boundary
import dotnet System.Version as Clr

type alias Version = Boundary.Version

version : Int -> Int -> Version
version =
    pure
    dotnet new Clr

compared : Version -> Maybe Version -> Int
compared =
    pure
    dotnet Clr.CompareTo

later : Version -> Version -> Bool
later one other =
    compared one (Just other) > 0
    """ (fun library ->
        boundary
            library
            "Versions"
            [ "Version" ]
            """[assembly: DotElm.ElmPackage("demo/inline@1.0.0")]
[assembly: DotElm.ElmTypeIs("Boundary.Version", typeof(System.Version))]
"""
        let program =
            "module Main exposing (answer)\n\nimport Spec\n\nanswer : Bool\n"
            + "answer =\n    Spec.later (Spec.version 1 10) (Spec.version 1 9)\n"
        sourceProject program (fun folder ->
            let fromHere path = Path.GetRelativePath(Directory.GetCurrentDirectory(), path)
            let library = Path.GetRelativePath(folder, library).Replace('\\', '/')
            File.WriteAllText(Path.Combine(folder, "dotelm.json"), $"{{\"libraries\":[\"{library}\"]}}")
            let out = Path.Combine(folder, "Main.dll")
            let code, output, errors = invoke [ "build"; "--project"; fromHere folder; "--out"; out ]
            Assert.True((code = 0), output + errors)
            let loaded = DotElm.Tests.Generated.Running(File.ReadAllBytes out)
            loaded.Start()
            Assert.Equal("True", loaded.Show("Main", "answer"))
            loaded.Context.Unload()))

[<Fact>]
let ``effects lists what a foreign module says is pure`` () =
    foreignLibrary
        ("foreign module Spec exposing (later, total)\n\nimport Task exposing (Task)\n\n"
         + "total : Int -> Int\ntotal =\n    pure\n\nlater : Task x Int\n")
        (fun folder ->
            let code, effects, errors = invoke [ "effects"; "--project"; folder ]
            Assert.True((code = 0), errors)
            Assert.Contains("pure: Spec.total at src/Spec.elm:7", effects)
            Assert.DoesNotContain("pure: Spec.later", effects))

let private buildErrors folder =
    let out = Path.Combine(folder, "Spec.dll")
    let code, output, errors = invoke [ "build"; "--project"; folder; "--out"; out ]
    Assert.NotEqual(0, code)
    output + errors

[<Theory>]
[<InlineData("String -> String",
             "pure\n    dotnet System.Math.Sqrt",
             "Declared String -> String, but .NET offers: Float -> Float.")>]
[<InlineData("Float -> Float", "dotnet System.Math.Sqrt", "Add pure if the function has no effects.")>]
[<InlineData("Int",
             "pure\n    dotnet System.Environment.TickCount64",
             "B002: not pure: Environment.get_TickCount64: reads the clock. Remove pure and declare a Task.")>]
[<InlineData("String",
             "pure\n    dotnet System.Net.Dns.GetHostName",
             "B002: not pure: Dns.GetHostName: uses the process")>]
[<InlineData("Int", "pure\n    dotnet System.Environment.CurrentManagedThreadId", "uses threads. Remove pure")>]
[<InlineData("Int", "pure\n    dotnet System.Threading.Thread.GetCurrentProcessorId", "uses threads. Remove pure")>]
[<InlineData("Float -> Float", "pure\n    dotnet System.Math.Sqr", "System.Math has no public Sqr")>]
[<InlineData("Float -> Float", "pure\n    dotnet System.Math.sqrt", "System.Math has no public sqrt, but Sqrt")>]
[<InlineData("Float -> Float", "pure\n    dotnet System.Maths.Sqrt", "there is no type System.Maths")>]
[<InlineData("Float -> Float", "pure\n    dotnet Sqrt", "Give the owner and the member, separated by a dot.")>]
[<InlineData("Float -> Float", "pure\n    dotnet math.Sqrt", "Put the name after the platform word.")>]
[<InlineData("Float -> Float", "pure\n    dotnet\n        System.Math.Sqrt", "unknown value 'pure'")>]
[<InlineData("Float -> Float", "pure\n    native Math.sqrt", "native is not built yet")>]
[<InlineData("Int -> Token", "pure\n    dotnet new System.Version", "[assembly: ElmTypeIs(")>]
let ``a line for .NET that does not fit says what to change`` (declared: string) (body: string) (expected: string) =
    let source = $"module Spec exposing (..)\n\ntype Token = Token\n\nanswer : {declared}\nanswer =\n    {body}\n"
    foreignLibrary source (fun folder -> Assert.Contains(expected, buildErrors folder))

/// A library whose project only names the package with Axial's files.
let private axialLibrary body action =
    let source = $"module Spec exposing (..)\n\nimport Task exposing (Task)\n\n\n{body}\n"
    foreignLibrary source (fun folder ->
        let version = typeof<Axial.FileSystem.IFileSystem>.Assembly.GetName().Version
        File.WriteAllText(
            // This process keeps what it loads, so each has a name of its own.
            Path.Combine(folder, Path.GetFileName folder + ".csproj"),
            $"""<Project Sdk="Microsoft.NET.Sdk">
    <PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup>
    <ItemGroup>
        <PackageReference Include="Axial.FileSystem" Version="{version.ToString 3}" />
    </ItemGroup>
</Project>"""
        )
        action folder)

/// Its error has nine cases, and what a mistake says is enough to write them.
[<Theory>]
[<InlineData("read : String -> Task String String",
             "",
             "Its Task fails with Axial.FileSystem.FileSystemError. Declare a custom type with the same cases")>]
[<InlineData("read : String -> Task Mistake String",
             "type Mistake = FileNotFound String | Gone | Io String",
             "PathTooLong, Unsupported, Unexpected; .NET has no Gone; the fields differ in Io.")>]
[<InlineData("read : String -> Task Mistake String",
             "type Mistake = FileNotFound String",
             "    | Unauthorized (Maybe String) String")>]
[<InlineData("read : String -> Task Mistake Int",
             "type Mistake = FileNotFound String",
             "but .NET offers: String -> Task FileSystemError String.")>]
let ``a type that does not have the cases of a Flow's error says which``
    (signature: string)
    (types: string)
    (expected: string)
    =
    axialLibrary $"{types}\n\n{signature}\nread =\n    dotnet Axial.FileSystem.FileSystem.readAllText" (fun folder ->
        Assert.Contains(expected, buildErrors folder))

[<Fact>]
let ``a Flow is work to be done and so not pure`` () =
    axialLibrary
        "read : String -> String\nread =\n    pure\n    dotnet Axial.FileSystem.FileSystem.readAllText"
        (fun folder -> Assert.Contains("so declare a Task and remove pure", buildErrors folder))

[<Fact>]
let ``an import of a C header says that it is not built yet`` () =
    foreignLibrary
        "module Spec exposing (one)\n\nimport native \"math.h\" as Math\n\none : Int\none = 1\n"
        (fun folder -> Assert.Contains("native is not built yet", buildErrors folder))

/// One error for the line, and none for the words in it.
[<Fact>]
let ``only a library can call .NET`` () =
    let source = "module Spec exposing (root)\n\nroot : Float -> Float\nroot =\n    pure\n    dotnet System.Math.Sqrt\n"
    sourceProject source (fun folder ->
        let errors = buildErrors folder
        Assert.Contains("R010: ", errors)
        Assert.Contains("Only a library can call .NET.", errors)
        Assert.Single(errors.Split '\n' |> Array.filter _.StartsWith("src/Spec.elm:")) |> ignore)

type Sized() =
    member _.Size = 1

type SizedAgain() =
    inherit Sized()
    member _.Size() = 2

/// One class cannot have both in C#, but one of them can come from the class below it.
[<Fact>]
let ``a method and a property of one name are not guessed between`` () =
    let inBoth = typeof<SizedAgain>
    let wanted: Bind.Wanted = {
        Elm = "size"
        Method = inBoth.FullName + ".Size"
        Pure = true
        PureBecause = None
        Total = true
        NeverNull = false
        Effect = None
        Borrowed = false
    }
    match Bind.candidates [ inBoth.Assembly ] Map.empty wanted with
    | Error reason ->
        let told = "has a method and a property named Size. Call the one you mean in a method of your own."
        Assert.EndsWith(told, reason)
    | Ok found -> failwith $"{found.Length} were found."

/// A program on .NET 8 can use a library whose only .NET is such lines.
[<Fact>]
let ``the code for a line is built for .NET 8 when the library needs no newer one`` () =
    let source = "module Spec exposing (root)\n\nroot : Float -> Float\nroot =\n    pure\n    dotnet System.Math.Sqrt\n"
    foreignLibrary source (fun folder ->
        let code, _, errors = invoke [ "check"; "--project"; folder ]
        Assert.True((code = 0), errors)
        let kept = Path.Combine(folder, "obj/dotelm-inline")
        let isOwn (path: string) = Path.GetFileName(Path.GetDirectoryName path) = Path.GetFileNameWithoutExtension path
        let own = Directory.GetFiles(kept, "DotElm.Inline.*.dll", SearchOption.AllDirectories) |> Array.find isOwn
        let target =
            Reflection.Assembly.Load(File.ReadAllBytes own)
            |> Reflection.CustomAttributeExtensions.GetCustomAttribute<Runtime.Versioning.TargetFrameworkAttribute>
        Assert.Equal(".NETCoreApp,Version=v8.0", target.FrameworkName))

[<Fact>]
let ``the foreign words remain ordinary Elm names in an application`` () =
    sourceProject """module Spec exposing (value)

dotnet : a -> a
dotnet argument = argument

native : Int
native = 1

pure : Int
pure = 2

value : Int -> Maybe Int
value = dotnet Maybe.Just
    """ (fun folder ->
        let code, output, errors = invoke [ "check"; "--project"; folder ]
        Assert.True((code = 0), output + errors))

[<Theory>]
[<InlineData("build --project .", "dotelm build still needs --out FILE.")>]
[<InlineData("build --release", "dotelm build still needs --project DIR and --out FILE.")>]
[<InlineData("test", "dotelm test still needs --project DIR.")>]
[<InlineData("nothing", "There is no command nothing.")>]
let ``a command says which options it still needs`` (written: string, expected: string) =
    let code, output, errors = invoke (List.ofArray (written.Split ' '))
    Assert.Equal((2, ""), (code, output))
    Assert.StartsWith(expected, errors)

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``pureBecause is needed when the purity is not known, and allows no effect that was found`` explain =
    let folder = Directory.CreateTempSubdirectory "dotelm-purity"
    try
        let list = Path.Combine(folder.FullName, "type.bind.json")
        let reason = if explain then ", \"pureBecause\": \"the caller only passes names from its own assembly\"" else ""
        let json =
            """{"package":"demo/types@1.0.0","module":"Types","types":{"Kind":"System.Type"},
                "functions":[{"elm":"lookup","method":"System.Type.GetType(System.String)","pure":true"""
        File.WriteAllText(list, json + reason + "}]}")
        let code, _, errors = invoke [ "bind"; list; "--library"; folder.FullName ]
        Assert.Equal((if explain then 0 else 1), code)
        Assert.Equal(explain, File.Exists(Path.Combine(folder.FullName, "Types.Bound.cs")))
        if explain then
            Assert.DoesNotContain("B003", errors)
            let made = File.ReadAllText(Path.Combine(folder.FullName, "src/Types.elm"))
            Assert.Contains("lookup =\n    pure \"the caller only passes names from its own assembly\"\n", made)
        else
            Assert.Contains("B003: purity is not known: Type.GetType: uses reflection", errors)
            Assert.Contains("explain why it holds with pureBecause", errors)
        File.WriteAllText(
            list,
            """{"package":"demo/types@1.0.0","module":"Types","functions":[
             {"elm":"parse","method":"System.Int32.Parse(System.String)","pure":true,"pureBecause":"only digits"}]}"""
        )
        let code, _, errors = invoke [ "bind"; list; "--library"; folder.FullName; "--check" ]
        Assert.Equal(1, code)
        Assert.Contains("B002", errors)
        Assert.Contains("Int32.Parse: uses the computer's language settings", errors)
    finally
        folder.Delete true

/// A library with one hand-written method for each of these, built with what it says on the error output.
let private handWrittenWith elm (methods: string) action =
    let folder = Directory.CreateTempSubdirectory "dotelm-purity"
    let previous = Console.Error
    use errors = new StringWriter()
    try
        let project =
            """<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup>
</Project>"""
        let source =
            "using System;\nusing DotElm;\n[assembly: ElmPackage(\"demo/prices@1.0.0\")]\n"
            + "public static class Prices {\n"
            + methods
            + "\n}\n"
        File.WriteAllText(Path.Combine(folder.FullName, "Prices.csproj"), project)
        File.WriteAllText(Path.Combine(folder.FullName, "Prices.cs"), source)
        let say (text: string) =
            Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
            File.WriteAllText(Path.Combine(folder.FullName, "src", "Prices.elm"), text)
        Option.iter say elm
        Console.SetError errors
        action say (fun () ->
            errors.GetStringBuilder().Clear() |> ignore
            let built = ForeignPurity.assembly folder.FullName |> Host.run
            built, errors.ToString())
    finally
        Console.SetError previous
        folder.Delete true

let private handWritten methods action = handWrittenWith None methods (fun _ build -> action build)

[<Fact>]
let ``hand-written code whose purity is not known needs a reason in its foreign module`` () =
    let claims (find: string) =
        "foreign module Prices exposing (find, fortyTwo, reflecting)\n\nimport Task exposing (Task)\n\n\n"
        + "find : Int\nfind =\n    "
        + find
        + "\n\n\nfortyTwo : Int\nfortyTwo =\n    pure\n\n\nreflecting : Task String Int\n"
    handWrittenWith (Some(claims "pure")) """
    [Elm("Prices.find")] public static long Find() => typeof(Prices).GetMethods().Length;
    [Elm("Prices.fortyTwo")] public static long FortyTwo() => 42;
    [Elm("Prices.reflecting")] public static DotElm.Core.Task<string, long> Reflecting() {
        var count = typeof(Prices).GetMethods().Length;
        return DotElm.Core.Work.Now<string, long>(_ => count);
    }""" (fun say build ->
        // It is told each time, and not only when the library is built.
        for _ in 1..2 do
            match build () with
            | Ok _, _ -> failwith "A claim that nobody has checked or explained was accepted."
            | Error reason, _ ->
                let line = reason.Split '\n' |> Assert.Single
                Assert.Contains("Prices.find: B003: purity is not known: Prices.Find → ", line)
                Assert.EndsWith(
                    "If it is pure, say why behind the word: pure \"the reason\". Otherwise give a Task.",
                    line
                )
        say (claims "pure \"The methods of a class are always the same\"")
        let built, errors = build ()
        Assert.Equal((true, ""), (Result.isOk built, errors))
        Assert.Equal((built, ""), build ()))

[<Fact>]
let ``a reason allows no effect that was found, and one that nobody needs is told`` () =
    let claims =
        "foreign module Prices exposing (clock, fortyTwo)\n\n\n"
        + "clock : Int\nclock =\n    pure \"It is a slow clock\"\n\n\n"
        + "fortyTwo : Int\nfortyTwo =\n    pure \"It is a number\"\n"
    let clock = "[Elm(\"Prices.clock\")] public static long Clock() => DateTime.UtcNow.Ticks;"
    let fortyTwo = "[Elm(\"Prices.fortyTwo\")] public static long FortyTwo() => 42;"
    handWrittenWith (Some claims) (clock + fortyTwo) (fun _ build ->
        match build () with
        | Ok _, _ -> failwith "The clock was accepted."
        | Error reason, errors ->
            Assert.Contains(
                "Prices.clock: B002: not pure: Prices.Clock → DateTime.get_UtcNow: reads the clock",
                reason
            )
            Assert.Contains("Prices.fortyTwo: warning: the check sees that it is pure. Remove the reason", errors))

[<Theory>]
[<InlineData("pure", "B003: purity is not known: Regex.Escape → ")>]
[<InlineData("pure", "say why behind the word: pure \"the reason\". Otherwise remove pure and declare a Task.")>]
[<InlineData("pure \"It only reads its text\"", "")>]
[<InlineData("pure \" \"", "expected a reason behind pure")>]
let ``a line whose purity is not known needs a reason`` (claim: string, expected: string) =
    let source =
        $"module Spec exposing (escape)\n\nescape : String -> String\nescape =\n    {claim}\n"
        + "    dotnet System.Text.RegularExpressions.Regex.Escape\n"
    foreignLibrary source (fun folder ->
        let code, output, errors = invoke [ "check"; "--project"; folder ]
        Assert.Equal((expected = ""), (code = 0))
        Assert.Contains(expected, output + errors)
        if code = 0 then
            Assert.DoesNotContain("B003", errors)
            let _, effects, _ = invoke [ "effects"; "--project"; folder ]
            Assert.Contains(
                "pure: Spec.escape calls System.Text.RegularExpressions.Regex.Escape at src/Spec.elm:6, "
                + "unchecked: It only reads its text",
                effects
            ))

[<Fact>]
let ``hand-written code with an effect outside a task is refused, with the path to it`` () =
    handWritten """
    [Elm("Prices.clock")] public static long Clock() => DateTime.UtcNow.Ticks;
    [Elm("Prices.fortyTwo")] public static long FortyTwo() => 42;
    [Elm("Prices.early")] public static DotElm.Core.Task<string, long> Early(string path) {
        var length = System.IO.File.ReadAllText(path).Length;
        return DotElm.Core.Work.Now<string, long>(_ => length);
    }
    [System.CodeDom.Compiler.GeneratedCode("dotelm bind", "1")]
    public static class Bindings {
        [Elm("Prices.generated")] public static long Generated() => DateTime.UtcNow.Ticks;
    }""" (fun build ->
        let expected = [
            "Prices.clock: B002: not pure: Prices.Clock → DateTime.get_UtcNow: reads the clock. "
            + "Give a Task that does this when it runs."
            "Prices.early: B002: works before its task runs: Prices.Early → File.ReadAllText: uses files. "
            + "Do this in the work that the task describes."
        ]
        // Nothing is kept of a library that was refused, so the next command refuses it again.
        for _ in 1..2 do
            match build () with
            | Error reason, _ ->
                let lines = reason.Split '\n'
                Assert.Equal(expected.Length, lines.Length)
                for line, ending in Seq.zip lines expected do
                    Assert.EndsWith("Prices.csproj: " + ending, line)
            | other -> failwith $"{other}")

[<Fact>]
let ``a folder given to format stands for its Elm files`` () =
    let tidy = "module Spec exposing (one)\n\n\none : Int\none =\n    1\n"
    project tidy (fun folder ->
        let write (name: string) =
            let path = IO.Path.Combine(folder, name)
            IO.Directory.CreateDirectory(IO.Path.GetDirectoryName path) |> ignore
            IO.File.WriteAllText(path, "module A exposing (a)\n\na=1\n")
            path
        let untidy = [ write "src/A.elm"; write "src/Deep/A.elm" ]
        // The code of others, and what tools make.
        for others in [ "elm-stuff/A.elm"; "node_modules/some/A.elm"; "tests/bin/Debug/A.elm"; "obj/A.elm" ] do
            write others |> ignore
        IO.File.WriteAllText(IO.Path.Combine(folder, "src", "notes.txt"), "a=1")
        let code, output, errors = invoke [ "format"; "--check"; folder ]
        Assert.Equal((1, ""), (code, errors))
        Assert.Equal<string list>(untidy, List.ofArray (output.TrimEnd().Split '\n'))
        Assert.Equal((0, "", ""), invoke [ "format"; folder ])
        Assert.Equal((0, "", ""), invoke [ "format"; "--check"; folder ]))

[<Fact>]
let ``what .NET builds beside the tests is no part of the project`` () =
    project "module Spec exposing (one)\n\n\none : Int\none =\n    1\n" (fun folder ->
        IO.Directory.CreateDirectory(IO.Path.Combine(folder, "src")) |> ignore
        IO.File.WriteAllText(
            IO.Path.Combine(folder, "src", "Shop.elm"),
            "module Shop exposing (a)\n\n\na : Int\na =\n    1\n"
        )
        let names () = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith) |> List.map _.Path
        let before = names ()
        // A test project in F# gets a copy of dotelm, with all of its libraries.
        for made in [ "tests/bin/Debug/libraries/Basics.elm"; "tests/obj/A.elm" ] do
            let path = IO.Path.Combine(folder, made)
            IO.Directory.CreateDirectory(IO.Path.GetDirectoryName path) |> ignore
            IO.File.WriteAllText(path, "module Basics exposing (a)\n\na=1\n")
        Assert.NotEmpty before
        Assert.Equal<string list>(before, names ())
        // For a whole check the compiler finds the files by itself.
        let own: Native.Own = {
            RepeatedImports = Settings.RepeatedImports.Refused
            Unwritten = Settings.Unwritten.NotAsked
            Folders = []
            Code = []
            Listed = None
            IsLibrary = false
        }
        match Native.errors folder own Project.Part.Everything |> Host.run with
        | Ok errors -> Assert.Empty errors
        | Error reason -> failwith reason)

/// A file stands here where a folder is needed.
[<Fact>]
let ``an output that cannot be written is named, and costs only itself`` () =
    let body = "module Spec exposing (always)\n\nalways : Int -> Bool\nalways number =\n    number == number\n"
    project body (fun folder ->
        let path = IO.Path.Combine(folder, "tests", "Spec.elm", "out")
        let code, output, errors = invoke [ "build"; "--project"; folder; "--out"; path ]
        Assert.Equal((2, ""), (code, output))
        Assert.Contains($"{path} could not be written", errors)
        let code, output, errors = invoke [ "prove"; "--project"; folder; "--review"; path ]
        Assert.Equal(2, code)
        Assert.Contains("proved", output)
        Assert.Contains($"{path} could not be written", errors))

/// Alone, because it counts what this whole process starts.
[<Fact>]
let ``a long suite does not start a process for each test`` () =
    let tests = [ for index in 1..200 -> $"test \"{index}\" (\\_ -> Expect.equal {index} {index})" ]
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Test exposing (describe, test)\n"
        + "suite = describe \"long\"\n    [ "
        + String.Join("\n    , ", tests)
        + "\n    ]\n"
    project body (fun folder ->
        let before = RuleRuns.started ()
        let code, output, errors = invoke [ "test"; "--project"; folder ]
        Assert.True((code = 0), output + errors)
        Assert.Contains("200 tests: 200 passed", output)
        Assert.InRange(RuleRuns.started () - before, 1, 3))

/// Alone, because it counts what this whole process starts.
[<Fact>]
let ``rules on lists share the processes that try them`` () =
    let rules = [
        for index in 1..60 ->
            $"rule{index} : List Int -> Bool\nrule{index} items =\n    count items + {index} >= {index}\n"
    ]
    let body =
        "module Spec exposing (..)\n\ncount : List Int -> Int\ncount items =\n    case items of\n        [] ->\n"
        + "            0\n\n        _ :: rest ->\n            1 + count rest\n\n"
        + "short : List Int -> Bool\nshort items =\n    count items < 3\n\n"
        + String.Join("\n", rules)
    project body (fun folder ->
        let before = RuleRuns.started ()
        let code, output, errors = invoke [ "prove"; "--project"; folder ]
        Assert.True((code = 1), output + errors)
        Assert.Contains("arguments [0, 0, 0]", output)
        Assert.InRange(RuleRuns.started () - before, 1, Environment.ProcessorCount))

/// Twenty values and a test of each, in a project of its own.
let private numbered action =
    let numbers = [ 0..19 ]
    let values = [ for number in numbers -> $"value{number} : Int\nvalue{number} =\n    {number * 10 + 5}\n" ]
    let tests = [
        for number in numbers -> $"test \"{number}\" (\\_ -> Expect.equal {number * 10 + 5} Spec.value{number})"
    ]
    let suite =
        "module SpecTests exposing (suite)\nimport Expect\nimport Spec\nimport Test exposing (describe, test)\n"
        + "suite = describe \"all\"\n    [ "
        + String.Join("\n    , ", tests)
        + "\n    ]\n"
    project ("module Spec exposing (..)\n\n" + String.Join("\n\n", values)) (fun folder ->
        Directory.CreateDirectory(Path.Combine(folder, "tests")) |> ignore
        File.WriteAllText(Path.Combine(folder, "tests", "SpecTests.elm"), suite)
        action numbers folder)

/// Alone, because it counts what this whole process starts. Each changed program is a program of its own, and one after
/// the other runs in the same process.
[<Fact>]
let ``changed programs share the processes that test them`` () =
    numbered (fun numbers folder ->
        let before = RuleRuns.started ()
        let code, output, errors = invoke [ "mutate"; "--project"; folder; "--count"; "40" ]
        Assert.True((code = 0), output + errors)
        // One for the program as it is, and at most one for each processor.
        Assert.InRange(RuleRuns.started () - before, 2, Environment.ProcessorCount + 1)
        let lines = output.Split '\n'
        for number in numbers do
            let own = lines |> Array.filter _.Contains($"`{number * 10 + 5}` ->")
            Assert.Equal(2, own.Length)
            for line in own do
                Assert.EndsWith($"caught: a test fails: SpecTests.suite/all/{number}", line))

/// The processes that this one started for tests and that still run.
let private workersLeft () =
    let isOurs (folder: string) =
        try
            let stat = File.ReadAllText(Path.Combine(folder, "stat"))
            let parent = stat.Substring(stat.LastIndexOf ')' + 2).Split(' ')[1]
            parent = string Environment.ProcessId
            && File.ReadAllText(Path.Combine(folder, "cmdline")).Contains "--internal-value-replay"
        with :? IOException ->
            false
    Directory.GetDirectories "/proc" |> Array.filter (fun folder -> File.Exists(folder + "/stat") && isOurs folder)

/// The checker that stays has the process of the last tests ready for the next.
[<Fact>]
let ``tests after an edit don't start a process`` () =
    numbered (fun _ folder ->
        use checker =
            new Everything.Checker(
                folder,
                Libraries.own,
                typeof<DotElm.Core.Order>.Assembly :: DotElm.Cli.Libraries.officialCode,
                TestSurroundings.current (),
                isAskedAgain = true
            )
        let check () = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith) |> checker.Check
        Assert.Equal(0, Everything.exitCode (check ()))
        Assert.Single(workersLeft ()) |> ignore
        let before = RuleRuns.started ()
        let spec = Directory.GetFiles(folder, "Spec.elm", SearchOption.AllDirectories) |> Array.exactlyOne
        let text = File.ReadAllText spec
        for edited, code in
            [ text.Replace("    15\n", "    16\n"), 1; text, 0; text.Replace("    15\n", "    10 + 5\n"), 0 ] do
            File.WriteAllText(spec, edited)
            Assert.Equal(code, Everything.exitCode (check ()))
        Assert.Equal(before, RuleRuns.started ()))
    Assert.Empty(workersLeft ())

[<Fact>]
let ``a process with older libraries isn't used again`` () =
    let library = Path.GetTempFileName()
    try
        use spare = new TestSuite.Spare()
        let session =
            new TestWorker.Session([||], [ library ], Verification.defaults.Limits, TestSurroundings.current ())
        spare.Keep([ library ], session)
        Assert.Equal(Some session, spare.Take [ library ])
        spare.Keep([ library ], session)
        File.WriteAllText(library, "newer")
        Assert.Equal(None, spare.Take [ library ])
    finally
        File.Delete library

/// An edit stops the search, whatever its tests are doing.
[<Fact>]
let ``a search that is stopped leaves no process behind`` () =
    numbered (fun _ folder ->
        let before = RuleRuns.started ()
        let sources = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith)
        let surroundings = TestSurroundings.current ()
        // The program as it is has one process, and the changed ones share as many as may work at once. A search that
        // waited for more than that would never be stopped.
        let enough = min 4 (1 + OwnThreads.perProcessor surroundings id)
        let mutable most = 0
        let go () =
            most <- max most (workersLeft ()).Length
            RuleRuns.started () - before < enough
        let found =
            Missing.look
                (Proving.Known [])
                go
                folder
                Libraries.own
                (typeof<DotElm.Core.Order>.Assembly :: DotElm.Cli.Libraries.officialCode)
                sources
                surroundings
                { Missing.defaults with Count = 40 }
                Set.empty
            |> Host.run
        Assert.Equal(Error "It was stopped.", found |> Result.map ignore)
        Assert.InRange(most, 1, Environment.ProcessorCount + 1)
        let clock = Diagnostics.Stopwatch.StartNew()
        while (workersLeft ()).Length > 0 && clock.ElapsedMilliseconds < 10000L do
            Threading.Thread.Sleep 20
        Assert.Empty(workersLeft ()))

[<Fact>]
let ``cases that are sent together stop at the first that fails`` () =
    let attempt number =
        if number < 0 then Some RuleRuns.discarded
        elif number = 3 then Some "three"
        else None
    let batch = RuleRuns.runBatch (fun () -> 0L) attempt [| 1; -1; 2; 3; 3; 4 |]
    let expected: RuleRuns.Batch = { Ran = 4; Met = 3; Failure = Some "three" }
    Assert.Equal(expected, batch)
    let batch = RuleRuns.runBatch (fun () -> 0L) attempt [| -1; 1 |]
    let expected: RuleRuns.Batch = { Ran = 2; Met = 1; Failure = None }
    Assert.Equal(expected, batch)

[<Fact>]
let ``cases that are sent together stop when their time is over, but one always runs`` () =
    let mutable time = 0L
    let slow _ =
        time <- time + 60L
        None
    let ran (cases: int array) = (RuleRuns.runBatch (fun () -> time) slow cases).Ran
    Assert.Equal(2, ran [| 1; 2; 3; 4 |])
    let stopped _ =
        time <- time + 500L
        None
    Assert.Equal(1, (RuleRuns.runBatch (fun () -> time) stopped [| 1; 2 |]).Ran)

/// Alone, because every other program that starts now makes the same file.
[<Fact>]
let ``what is made once leaves no mark of who makes it`` () =
    let made = Path.GetDirectoryName(Libraries.quickCompiler.Force())
    let marks () = Directory.GetFiles(made, "*.making")
    // An older version left them.
    marks () |> Array.iter File.Delete
    let provided = Directory.GetFiles(made, "provided-*")
    Assert.NotEmpty provided
    provided |> Array.iter File.Delete
    let prepare _ = Native.prepared |> Host.run |> Result.defaultWith failwith
    Assert.Single(Array.Parallel.map prepare [| 1..8 |] |> Array.distinct) |> ignore
    Assert.Single(Directory.GetFiles(made, "provided-*")) |> ignore
    Assert.Empty(marks ())
