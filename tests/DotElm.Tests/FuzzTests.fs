module DotElm.Tests.FuzzTests

open System.IO
open System.Text.Json.Nodes
open DotElm.Cli
open DotElm.Compiler.Checking
open DotElm.Tests.VerificationTests
open Xunit

let private catalog =
    lazy
        (Catalogs.load Project.libraries
         |> DotElm.Cli.Host.run
         |> Result.bind Project.withTests
         |> Result.defaultWith (Diagnostics.text >> failwith))

let private run count evaluationMilliseconds shrinkMilliseconds folder =
    // Keep every sample, but do not spend production-sized budgets on deliberately endless work.
    let settings = {
        Verification.defaults with
            Count = count
            Limits = {
                Verification.defaults.Limits with
                    EvaluationMilliseconds = evaluationMilliseconds
                    FuzzMilliseconds = 1000
                    ShrinkMilliseconds = shrinkMilliseconds
            }
    }
    let report =
        TestSuite.run
            catalog.Value
            [ typeof<DotElm.Core.Order>.Assembly ]
            (TestSurroundings.current ())
            folder
            None
            settings
    Verification.exitCode report, Verification.json report, ""

let private source first second =
    "module Spec exposing (suite)\nimport Expect\nimport Fuzz\nimport Test exposing (describe, fuzz)\n"
    + "suite = describe \"streams\" [ "
    + first
    + ", "
    + second
    + " ]\n"

let private sample = "fuzz Fuzz.int \"sample\" (\\value -> Expect.equal value value)"
let private other = "fuzz Fuzz.int \"other\" (\\value -> Expect.equal value value)"
let private sampleResult output =
    JsonNode.Parse(output: string).["results"].AsArray()
    |> Seq.find (fun result -> result["id"].GetValue<string>().EndsWith("/sample"))

[<Fact>]
let ``sample streams depend on seed and leaf identity not discovery order or filtering`` () =
    project (source sample other) (fun folder ->
        let arguments = [ "test"; "--project"; folder; "--count"; "12"; "--seed"; "41"; "--format"; "json" ]
        let code, all, errors = invoke arguments
        Assert.True((code = 0), all + errors)
        let code, selected, _ = invoke (arguments @ [ "--test"; "Spec.suite/streams/sample" ])
        Assert.Equal(0, code)
        Assert.Equal((sampleResult all).ToJsonString(), (sampleResult selected).ToJsonString())
        File.WriteAllText(Path.Combine(folder, "tests/Spec.elm"), source other sample)
        let code, reordered, _ = invoke arguments
        Assert.Equal(0, code)
        Assert.Equal(
            (sampleResult all).["basis"].GetValue<string>(),
            (sampleResult reordered).["basis"].GetValue<string>()
        )
        let code, changed, _ = invoke (arguments @ [ "--seed"; "42" ])
        Assert.Equal(0, code)
        Assert.NotEqual<string>(
            (sampleResult all).["basis"].GetValue<string>(),
            (sampleResult changed).["basis"].GetValue<string>()
        ))

[<Fact>]
let ``hanging fuzz generation and shrinking fail while the next leaf still runs`` () =
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Fuzz\nimport Random\nimport Shrink\n"
        + "import Test exposing (describe, test, fuzz)\nloop value = loop value\nsuite = describe \"bounded\"\n"
        + "    [ fuzz (Fuzz.custom (Random.map (\\_ -> loop 0) (Random.constant ())) Shrink.noShrink) \"generating\""
        + " (\\_ -> Expect.fail \"fail\")\n    , test \"between\" (\\_ -> Expect.pass)\n"
        + "    , fuzz (Fuzz.custom (Random.constant 5) loop) \"shrinking\" (\\_ -> Expect.fail \"fail\")\n"
        + "    , test \"after\" (\\_ -> Expect.pass)\n    ]\n"
    project body (fun folder ->
        let code, output, errors = run 1 1000 100 folder
        Assert.True((code = 1), output + errors)
        let found =
            JsonNode.Parse(output).["results"].AsArray()
            |> Seq.map (fun result -> result["id"].GetValue<string>(), result["code"].GetValue<string>())
            |> Map.ofSeq
        for name, expected in [ "generating", "V004"; "between", "V001"; "shrinking", "V004"; "after", "V001" ] do
            Assert.Equal(Some expected, found |> Map.tryFind $"Spec.suite/bounded/{name}"))

[<Theory>]
[<InlineData("Fuzz.int", "Expect.atMost 100 value", "101", "shrinking completed", 2000)>]
[<InlineData("Fuzz.custom (Random.constant 5) (\\n -> Shrink.map (always (n + 1)) (Shrink.bool True))",
             "Expect.fail \"no\"",
             "",
             "a smaller failing value may exist",
             100)>]
let ``a failure found by sampling stays a failure however long shrinking takes`` fuzzer body given shrink budget =
    let source =
        "module Spec exposing (suite)\nimport Expect\nimport Fuzz\nimport Random\nimport Shrink\n"
        + "import Test exposing (fuzz)\n"
        + $"suite = fuzz ({fuzzer}) \"found\" (\\value -> {body})\n"
    project source (fun folder ->
        let defaults = Verification.defaults
        let code, output, errors = run defaults.Count defaults.Limits.EvaluationMilliseconds budget folder
        Assert.True((code = 1), output + errors)
        let result = JsonNode.Parse(output).["results"].[0]
        Assert.True((result["code"].GetValue<string>() = "V002"), output)
        Assert.Contains(given, result["arguments"].GetValue<string>())
        Assert.Contains(shrink, result["shrink"].GetValue<string>()))
