[<Xunit.Collection("serial")>]
module DotElm.Tests.VerificationSelectionTests

open System
open System.Text.Json.Nodes
open DotElm.Compiler
open DotElm.Tests.VerificationTests
open Xunit

let private codes (output: string) =
    JsonNode.Parse(output).["results"].AsArray()
    |> Seq.map (fun item -> item["id"].GetValue<string>(), item["code"].GetValue<string>())
    |> Map.ofSeq

[<Theory>]
[<InlineData("module Spec exposing (value)\nvalue = 42")>]
[<InlineData("module Spec exposing (suite)\ntype Test = Fake\nsuite : Test\nsuite = Fake")>]
let ``no tests and same named unrelated types are request errors`` source =
    project source (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 2), output + errors)
        Assert.Contains("No exposed Test.Test", JsonNode.Parse(output).["requestError"].GetValue<string>()))

[<Theory>]
[<InlineData("--count", "0")>]
[<InlineData("--count", "100001")>]
[<InlineData("--count", "not-an-integer")>]
[<InlineData("--seed", "2147483648")>]
[<InlineData("--seed", "-2147483649")>]
[<InlineData("--test", "absent")>]
[<InlineData("--test", "")>]
let ``invalid requests never become green reports`` option value =
    project
        "module Spec exposing (suite)\nimport Test\nimport Expect\nsuite = Test.test \"good\" (\\_ -> Expect.pass)"
        (fun folder ->
            let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json"; option; value ]
            Assert.True((code = 2), output + errors)
            let node = JsonNode.Parse output
            Assert.Equal("invalid-request", node["decision"].GetValue<string>())
            Assert.False(node["release"].["accepted"].GetValue<bool>()))

[<Fact>]
let ``skip and only retain focused out and skipped leaves without executing them`` () =
    project """module Spec exposing (suite, independent)
import Expect
import Test exposing (describe, test, skip, only)
suite = describe "controls"
    [ skip (test "skipped" (\_ -> Debug.todo "must not execute skipped"))
    , test "out" (\_ -> Debug.todo "must not execute focused out")
    , only (test "focused" (\_ -> Expect.pass))
    ]
independent = test "other" (\_ -> Debug.todo "global focus must exclude this root")
    """ (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 1), output + errors)
        Assert.Equal<Map<string, string>>(
            Map.ofList [
                "Spec.suite/controls/skipped", "V006"
                "Spec.suite/controls/out", "V006"
                "Spec.suite/controls/focused", "V001"
                "Spec.independent/other", "V006"
            ],
            codes output
        ))

[<Fact>]
let ``each todo is a failure that was not run, told apart by its place`` () =
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Test exposing (describe, test, todo)\n"
        + "suite = describe \"pending\" [ todo \"later\", todo \"much later\", test \"good\" (\\_ -> Expect.pass) ]\n"
    project body (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 1), output + errors)
        let expected =
            Map.ofList [
                "Spec.suite/pending/unnamed%201", "V005"
                "Spec.suite/pending/unnamed%202", "V005"
                "Spec.suite/pending/good", "V001"
            ]
        Assert.Equal<Map<string, string>>(expected, codes output)
        Assert.Contains("much later", output)
        let code, chosen, _ =
            invoke [ "test"; "--project"; folder; "--format"; "json"; "--test"; "Spec.suite/pending/unnamed%202" ]
        Assert.Equal(1, code)
        Assert.Contains("much later", chosen))

[<Theory>]
[<InlineData("Test.describe \"empty\" []")>]
[<InlineData("Test.describe \"duplicate\" (List.repeat 2 (Test.test \"same\" (\\_ -> Expect.pass)))")>]
let ``declared empty and duplicate suites fail instead of disappearing`` expression =
    project ("module Spec exposing (suite)\nimport Test\nimport Expect\nsuite = " + expression) (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 1), output + errors)
        Assert.Contains(codes output |> Map.values, fun code -> code = "V011"))

[<Fact>]
let ``exposed aggregates are separate roots and root and leaf selection are exact`` () =
    project """module Spec exposing (suite, child)
import Expect
import Test exposing (describe, test)
child = test "part/雪" (\_ -> Expect.pass)
suite = describe "aggregate" [ child ]
    """ (fun folder ->
        let arguments = [ "test"; "--project"; folder; "--format"; "json" ]
        let code, output, errors = invoke arguments
        Assert.True((code = 0), output + errors)
        let found = codes output
        Assert.Equal(2, found.Count)
        for selected in [ "Spec.child"; "Spec.child/part%2F%E9%9B%AA"; "Spec.suite" ] do
            let code, chosen, _ = invoke (arguments @ [ "--test"; selected ])
            Assert.Equal(0, code)
            Assert.Equal(1, (codes chosen).Count)
            Assert.False(JsonNode.Parse(chosen).["release"].["accepted"].GetValue<bool>()))

[<Fact>]
let ``the text says what failed and why, then counts everything`` () =
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Fuzz\nimport Test exposing (describe, test, fuzz)\n"
        + "suite = describe \"parity\"\n    [ test \"good\" (\\_ -> Expect.pass)\n"
        + "    , test \"bad\" (\\_ -> Expect.equal \"left\" \"right\")\n"
        + "    , fuzz (Fuzz.intRange 10 50) \"found\" (\\value -> Expect.equal 0 value)\n"
        + "    , fuzz Fuzz.int \"sampled\" (\\value -> Expect.equal value value)\n    ]\n"
    project body (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--count"; "7" ]
        Assert.True((code = 1), output + errors)
        for expected in
            [
                "tests/Spec.elm:"
                "V002: failed: Spec.suite/parity/bad"
                "    \"left\""
                "V002: failed: Spec.suite/parity/found"
                "    with 10"
                "4 tests: 1 passed, 2 failed, 1 passed on samples (7 cases by default, seed 0; not proved)"
            ] do
            Assert.Contains(expected, output)
        Assert.DoesNotContain("parity/good", output)
        Assert.DoesNotContain("fingerprint", output.ToLowerInvariant()))

[<Fact>]
let ``a long suite does not start a process for each test`` () =
    let tests = [ for index in 1..200 -> $"test \"{index}\" (\\_ -> Expect.equal {index} {index})" ]
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Test exposing (describe, test)\n"
        + "suite = describe \"long\"\n    [ "
        + String.Join("\n    , ", tests)
        + "\n    ]\n"
    project body (fun folder ->
        let before = ChecksReplay.started ()
        let code, output, errors = invoke [ "test"; "--project"; folder ]
        Assert.True((code = 0), output + errors)
        Assert.Contains("200 tests: 200 passed", output)
        Assert.InRange(ChecksReplay.started () - before, 1, 3))

[<Fact>]
let ``a label that looks like a made up name still runs its test`` () =
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Test exposing (describe, test)\n"
        + "suite = describe \"unnamed group\" [ test \"unnamed 1\" (\\_ -> Expect.equal 1 2) ]\n"
    project body (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 1), output + errors)
        Assert.Equal("V002", (codes output)["Spec.suite/unnamed%20group/unnamed%201"]))

[<Fact>]
let ``a failure longer than the output limit is still a failure`` () =
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Test\n"
        + "suite = Test.test \"long\" (\\_ -> Expect.equal [] (List.range 1 9000))\n"
    project body (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 1), output + errors)
        Assert.Equal("V002", (codes output)["Spec.suite/long"]))

[<Theory>]
[<InlineData("bad : Test\nbad = test \"bad\" (\\_ -> Expect.fail \"no\")", "bad")>]
[<InlineData("more = [ test \"bad\" (\\_ -> Expect.fail \"no\") ]", "more")>]
let ``a test that no exposed suite uses fails the run instead of never running`` declaration name =
    let body =
        "module Spec exposing (good, more)\nimport Expect\nimport Test exposing (Test, describe, test)\n"
        + "good = describe \"good\" [ used ]\nused = test \"used\" (\\_ -> Expect.pass)\n"
        + (if name = "more" then "" else "more = 1\n")
        + declaration
        + "\n"
    project body (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 1), output + errors)
        let expected = Map.ofList [ "Spec.good/good/used", "V001"; "Spec." + name, "V011" ]
        Assert.Equal<Map<string, string>>(expected, codes output)
        let code, _, _ = invoke [ "test"; "--project"; folder; "--test"; "Spec.good" ]
        Assert.Equal(0, code))

let private priced =
    "module Price exposing (discounted, unused)\n\ndiscounted : Int -> Int\ndiscounted price =\n"
    + "    if price > 100 then\n        price - 10\n\n    else\n        price\n\n"
    + "unused : Int -> Int\nunused price =\n    price + 7\n"

[<Fact>]
let ``mutate counts a change that only a test notices as caught and leaves the tests alone`` () =
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Price\nimport Test exposing (describe, test)\n"
        + "suite = describe \"price\"\n    [ test \"high\" (\\_ -> Expect.equal 191 (Price.discounted 201))\n"
        + "    , test \"already wrong\" (\\_ -> Expect.equal 0 (Price.discounted 5))\n    ]\n"
    project body (fun folder ->
        let source = System.IO.Path.Combine(folder, "src")
        System.IO.Directory.CreateDirectory source |> ignore
        System.IO.File.WriteAllText(System.IO.Path.Combine(source, "Price.elm"), priced)
        let code, output, errors = invoke [ "mutate"; "--project"; folder; "--count"; "40"; "--format"; "json" ]
        Assert.True((code = 0), output + errors)
        let report = JsonNode.Parse output
        let mutants = report["mutants"].AsArray()
        let text (item: JsonNode) (name: string) = item[name].GetValue<string>()
        Assert.All(mutants, fun mutant -> Assert.Equal("src/Price.elm", text mutant "File"))
        let outcomes line =
            mutants
            |> Seq.filter (fun mutant -> mutant["Line"].GetValue<int>() = line)
            |> Seq.map (fun mutant -> text mutant "Outcome", text mutant "Detail")
            |> Set.ofSeq
        // The test at 201 sees the amount taken off, and nothing sees `unused`.
        Assert.Contains(("KILLED-BY-TEST", "Spec.suite/price/high"), outcomes 6)
        Assert.Contains(("MISSED", ""), outcomes 13)
        Assert.DoesNotContain(outcomes 13, fun (outcome, _) -> outcome = "KILLED-BY-TEST")
        Assert.DoesNotContain(mutants, fun mutant -> text mutant "Detail" = "Spec.suite/price/already%20wrong")
        Assert.Contains("already%20wrong", report["baselineFailures"].ToJsonString()))

[<Theory>]
[<InlineData("Test.test \"unit\" (\\_ -> Expect.equal 8 (Price.unused 1))", true, "1 test: 1 passed")>]
[<InlineData("Test.fuzz Fuzz.int \"sampled\" (\\n -> Expect.equal n n)", true, "1 passed on samples")>]
[<InlineData("Test.test \"unit\" (\\_ -> Expect.equal 9 (Price.unused 1))", false, "V002: failed: Spec.suite/unit")>]
[<InlineData("Test.skip (Test.test \"unit\" (\\_ -> Expect.pass))", false, "1 skipped")>]
let ``a release is built only when every test ran and passed`` suite builds said =
    let body =
        "module Spec exposing (suite)\nimport Expect\nimport Fuzz\nimport Price\nimport Test\nsuite = " + suite + "\n"
    project body (fun folder ->
        let source = System.IO.Path.Combine(folder, "src")
        System.IO.Directory.CreateDirectory source |> ignore
        System.IO.File.WriteAllText(System.IO.Path.Combine(source, "Price.elm"), priced)
        let out = System.IO.Path.Combine(folder, "out.dll")
        let code, output, errors = invoke [ "build"; "--project"; folder; "--out"; out; "--release" ]
        Assert.True((code = 0) = builds, output + errors)
        Assert.Equal(builds, System.IO.File.Exists out)
        Assert.Contains(said, errors)
        // An ordinary build does not wait for the tests.
        let code, _, errors = invoke [ "build"; "--project"; folder; "--out"; out ]
        Assert.True((code = 0), errors))
