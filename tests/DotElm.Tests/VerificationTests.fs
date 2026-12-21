[<Xunit.Collection("serial")>]
module DotElm.Tests.VerificationTests

open System
open System.IO
open System.Text.Json.Nodes
open DotElm.Cli
open Xunit

[<Theory>]
[<InlineData("Spec.suite/domain/broken", 0, -2084319785)>]
[<InlineData("Spec.suite/domain/broken", -12345, 1320089243)>]
[<InlineData("雪/part", 2147483647, 1549143259)>]
[<InlineData("", -2147483648, 467811045)>]
let ``leaf streams have fixed UTF8 length and signed seed vectors`` identifier seed expected =
    Assert.Equal(expected, TestSuite.leafSeed identifier seed)

let internal invoke arguments =
    let previous, errors = Console.Out, Console.Error
    use output = new StringWriter()
    use problems = new StringWriter()
    try
        Console.SetOut output
        Console.SetError problems
        let code = Program.main (List.toArray arguments)
        code, output.ToString(), problems.ToString()
    finally
        Console.SetOut previous
        Console.SetError errors

let internal project (body: string) action =
    let folder = Directory.CreateTempSubdirectory("dotelm-suite-")
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "tests")) |> ignore
        File.WriteAllText(Path.Combine(folder.FullName, "tests/Spec.elm"), body)
        action folder.FullName
    finally
        folder.Delete true

[<Fact>]
let ``the test command reports an unequal leaf beside a passing leaf`` () =
    project """module Spec exposing (suite)
import Expect
import Test exposing (describe, test)
suite = describe "mixed"
    [ test "good" (\_ -> Expect.equal 1 1)
    , test "broken" (\_ -> Expect.equal 1 2)
    ]
    """ (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 1), $"exit {code}: {output}\n{errors}")
        let node = JsonNode.Parse output
        Assert.Equal(2, node["version"].GetValue<int>())
        let results =
            node["results"].AsArray()
            |> Seq.map (fun item -> item["id"].GetValue<string>(), item["code"].GetValue<string>())
            |> Map.ofSeq
        Assert.True(results.ContainsKey "Spec.suite/mixed/good", output)
        Assert.Equal("V001", results["Spec.suite/mixed/good"])
        Assert.Equal("V002", results["Spec.suite/mixed/broken"])
        Assert.False(node["release"].["accepted"].GetValue<bool>()))

[<Fact>]
let ``unchanged upstream style unit fuzz and fuzz2 APIs execute`` () =
    let source = File.ReadAllText(Path.Combine(Libraries.root, "tests/elm/compatibility/Spec.elm"))
    project source (fun folder ->
        let code, output, errors =
            invoke [ "test"; "--project"; folder; "--seed"; "-17"; "--count"; "12"; "--format"; "json" ]
        Assert.True((code = 0), output + errors)
        let node = JsonNode.Parse output
        let codes =
            node["results"].AsArray()
            |> Seq.map (fun item -> item["code"].GetValue<string>())
            |> Seq.countBy id
            |> Map.ofSeq
        Assert.Equal(3, codes["V001"])
        Assert.Equal(2, codes["Q004"])
        Assert.Equal(24, node["work"].["generated"].GetValue<int>())
        Assert.Equal(24, node["work"].["admitted"].GetValue<int>()))

[<Fact>]
let ``the same seed keeps the same generated cases and upstream shrunk failure when selected`` () =
    project """module Spec exposing (suite)
import Expect
import Fuzz
import Test exposing (describe, fuzz)
suite = describe "domain"
    [ fuzz (Fuzz.intRange 10 50) "broken" (\value -> Expect.equal 0 value)
    , fuzz Fuzz.int "good" (\value -> Expect.equal value value)
    ]
    """ (fun folder ->
        let arguments = [ "test"; "--project"; folder; "--seed"; "-12345"; "--count"; "5"; "--format"; "json" ]
        let code, first, errors = invoke arguments
        Assert.True((code = 1), first + errors)
        let code, repeated, _ = invoke arguments
        Assert.Equal(1, code)
        Assert.Equal(first, repeated)
        let code, selected, _ = invoke (arguments @ [ "--test"; "Spec.suite/domain/broken" ])
        Assert.Equal(1, code)
        let broken (text: string) =
            let results = JsonNode.Parse(text).["results"].AsArray()
            Assert.Contains(results, fun item -> item["id"].GetValue<string>().EndsWith("/broken"))
            results |> Seq.find (fun item -> item["id"].GetValue<string>().EndsWith("/broken"))
        Assert.Equal((broken first).ToJsonString(), (broken selected).ToJsonString())
        Assert.Equal("V002", (broken first).["code"].GetValue<string>())
        Assert.Contains("10", (broken first).["arguments"].GetValue<string>())
        Assert.Contains("fresh worker reproduced", (broken first).["basis"].GetValue<string>()))
