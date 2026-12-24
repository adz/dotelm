module DotElm.Tests.SnapshotTests

open System.IO
open System.Text.Json.Nodes
open DotElm.Tests.VerificationTests
open Xunit

let private suite tests =
    "module Spec exposing (suite)\nimport DotElm.Snapshot as Snapshot\nimport Expect\nimport Fuzz\n"
    + "import Test exposing (describe, fuzz, test)\n"
    + $"suite = describe \"s\" [ {tests} ]\n"

let private one name content =
    let quoted (value: string) = "\"" + value.Replace("\n", "\\n").Replace("\r", "\\u{000D}") + "\""
    $"test \"t\" (\\_ -> Snapshot.text {quoted name} {quoted content})"

let private write folder tests = File.WriteAllText(Path.Combine(folder, "tests/Spec.elm"), suite tests)

let private files folder =
    let place = Path.Combine(folder, "tests/snapshots")
    if Directory.Exists place then
        Directory.GetFiles(place, "*", SearchOption.AllDirectories)
        |> Array.map (fun path -> Path.GetRelativePath(place, path).Replace('\\', '/'), File.ReadAllText path)
        |> Map.ofArray
    else
        Map.empty

let private run folder =
    let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
    let results = JsonNode.Parse(output).["results"].AsArray()
    Assert.True(results.Count > 0, output + errors)
    code, results |> Seq.map (fun item -> item["code"].GetValue<string>()) |> List.ofSeq, output

[<Fact>]
let ``only approve writes snapshots, and a change fails until it is approved`` () =
    project (suite (one "page" "a\nb\nc")) (fun folder ->
        for _ in 1..2 do
            let code, codes, _ = run folder
            Assert.Equal((1, [ "V007" ]), (code, codes))
            Assert.Empty(files folder)
        let code, output, errors = invoke [ "approve"; "--project"; folder ]
        Assert.True((code = 0), output + errors)
        Assert.Equal("added tests/snapshots/Spec.suite/s/t/page.txt\n", output)
        let approved = files folder
        Assert.Equal<Map<string, string>>(Map.ofList [ "Spec.suite/s/t/page.txt", "a\nb\nc" ], approved)
        let code, codes, _ = run folder
        Assert.Equal((0, [ "V001" ]), (code, codes))
        write folder (one "page" "a\nB\nc")
        let code, codes, _ = run folder
        Assert.Equal((1, [ "V008" ]), (code, codes))
        let _, text, _ = invoke [ "test"; "--project"; folder ]
        Assert.Contains("     a\n    -b\n    +B\n     c\n", text)
        Assert.Contains("dotelm approve", text)
        Assert.Equal<Map<string, string>>(approved, files folder)
        let code, _, _ = invoke [ "approve"; "--project"; folder; "--test"; "Spec.suite/s/t" ]
        Assert.Equal(0, code)
        Assert.Equal("a\nB\nc", (files folder)["Spec.suite/s/t/page.txt"]))

[<Fact>]
let ``content is compared exactly`` () =
    let cases = [ "a", "a\n"; "a\n", "a\r\n"; "a ", "a"; "\u00e9", "e\u0301" ]
    let tests choose =
        cases
        |> List.mapi (fun number case -> (one "x" (choose case)).Replace("test \"t\"", $"test \"t{number}\""))
        |> String.concat ", "
    project (suite (tests fst)) (fun folder ->
        let code, _, errors = invoke [ "approve"; "--project"; folder ]
        Assert.True((code = 0), errors)
        write folder (tests snd)
        let code, codes, _ = run folder
        Assert.Equal((1, List.replicate cases.Length "V008"), (code, codes)))

[<Fact>]
let ``no name of a test or snapshot leaves the snapshot folder`` () =
    let tests =
        "describe \".\" [ test \"..\" (\\_ -> Snapshot.text \"..\" \"1\"), "
        + "test \"/etc\" (\\_ -> Snapshot.text \"../../../../up\" \"2\") ]"
    project (suite tests) (fun folder ->
        let before = Directory.GetFiles(folder, "*", SearchOption.AllDirectories).Length
        let code, _, errors = invoke [ "approve"; "--project"; folder ]
        Assert.True((code = 0), errors)
        Assert.Equal(2, (files folder).Count)
        Assert.Equal(before + 2, Directory.GetFiles(folder, "*", SearchOption.AllDirectories).Length)
        let code, _, _ = run folder
        Assert.Equal(0, code))

[<Fact>]
let ``a failing test has nothing to approve`` () =
    let tests =
        "test \"bad\" (\\_ -> Expect.all [ Snapshot.text \"x\", always (Expect.fail \"no\") ] \"content\"), "
        + "test \"twice\" (\\_ -> Expect.all [ Snapshot.text \"x\", always (Snapshot.text \"x\" \"2\") ] \"1\"), "
        + "test \"good\" (\\_ -> Snapshot.text \"x\" \"content\")"
    project (suite tests) (fun folder ->
        let code, output, errors = invoke [ "approve"; "--project"; folder ]
        Assert.Equal(1, code)
        Assert.Equal("added tests/snapshots/Spec.suite/s/good/x.txt\n", output)
        Assert.Contains("V002: failed: Spec.suite/s/bad", errors)
        Assert.Contains("V011: invalid-suite: Spec.suite/s/twice", errors))

[<Fact>]
let ``a file that no test uses is named and kept`` () =
    project (suite (one "old" "1")) (fun folder ->
        invoke [ "approve"; "--project"; folder ] |> ignore
        write folder (one "new" "1")
        invoke [ "approve"; "--project"; folder ] |> ignore
        let code, output, _ = invoke [ "test"; "--project"; folder ]
        Assert.Equal(0, code)
        Assert.Contains("Not used by any test: tests/snapshots/Spec.suite/s/t/old.txt", output)
        Assert.Equal(2, (files folder).Count))

[<Fact>]
let ``mutate catches a change that only a snapshot shows, and writes nothing`` () =
    let tests = "test \"t\" (\\_ -> Snapshot.text \"x\" (String.fromInt (Price.total 3)))"
    project ((suite tests).Replace("import Fuzz\n", "import Fuzz\nimport Price\n")) (fun folder ->
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        let source = "module Price exposing (total)\n\ntotal : Int -> Int\ntotal price =\n    price + 4\n"
        File.WriteAllText(Path.Combine(folder, "src/Price.elm"), source)
        invoke [ "approve"; "--project"; folder ] |> ignore
        let before = files folder
        let code, output, errors = invoke [ "mutate"; "--project"; folder; "--count"; "4" ]
        Assert.True((code = 0), output + errors)
        Assert.Contains("caught: a test fails: Spec.suite/s/t", output)
        Assert.DoesNotContain("too weak", output)
        Assert.Equal<Map<string, string>>(before, files folder))
