/// Tests that call the tool's entry point and read what it prints: they replace the process's console, so they run
/// alone.
[<Xunit.Collection("serial")>]
module DotElm.Tests.CliOutputTests

open System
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
        let code = DotElm.Cli.Program.main [| "prove"; "--project"; folder.FullName; "--full"; "--format"; "json" |]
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

[<Theory>]
[<InlineData("build --project .", "dotelm build still needs --out FILE.")>]
[<InlineData("build --release", "dotelm build still needs --project DIR and --out FILE.")>]
[<InlineData("test", "dotelm test still needs --project DIR.")>]
[<InlineData("nothing", "There is no command nothing.")>]
let ``a command says which options it still needs`` (written: string, expected: string) =
    let code, output, errors = invoke (List.ofArray (written.Split ' '))
    Assert.Equal((2, ""), (code, output))
    Assert.StartsWith(expected, errors)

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
        // What elm-format leaves alone in a folder too: the code of others.
        for others in [ "elm-stuff/A.elm"; "node_modules/some/A.elm" ] do
            write others |> ignore
        IO.File.WriteAllText(IO.Path.Combine(folder, "src", "notes.txt"), "a=1")
        let code, output, errors = invoke [ "format"; "--check"; folder ]
        Assert.Equal((1, ""), (code, errors))
        Assert.Equal<string list>(untidy, List.ofArray (output.TrimEnd().Split '\n'))
        Assert.Equal((0, "", ""), invoke [ "format"; folder ])
        Assert.Equal((0, "", ""), invoke [ "format"; "--check"; folder ]))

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
        let code, output, errors = invoke [ "prove"; "--full"; "--project"; folder ]
        Assert.True((code = 1), output + errors)
        Assert.Contains("arguments [0, 0, 0]", output)
        Assert.InRange(RuleRuns.started () - before, 1, Environment.ProcessorCount))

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
