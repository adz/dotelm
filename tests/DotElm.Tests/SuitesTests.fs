/// The compiler that is written in Elm makes one program of all tests of a project. It finds the same tests as the one
/// in F#, which makes a program for each value of type `Test`, and they give the same answers.
module DotElm.Tests.SuitesTests

open System
open System.Collections.Generic
open System.IO
open System.Text
open System.Text.Json.Nodes
open DotElm
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Core
open DotElm.Tests.Libraries
open Xunit

let private assemblies = typeof<Order>.Assembly :: Libraries.officialCode

let private catalog =
    lazy
        (Catalogs.loadWith Project.libraries Libraries.official
         |> Host.run
         |> Result.bind Project.withTests
         |> Result.defaultWith (Diagnostics.text >> failwith))

let private none: Native.Own = { RepeatedImports = RepeatedImports.Refused; Folders = []; Code = []; Listed = None }

let private started (image: byte array) =
    use stream = new MemoryStream(image)
    let program = DotElm.Host.Load stream
    program.Start()
    let run = program.Main :?> Fn<ElmList<int64>, string>
    fun (words: int64 list) -> run.Call(ElmList<int64>.Of(List.toArray words))

/// What both say about the tests in this folder: the roots with their places, the tests that never run, and for each
/// root what its tests are and what they give.
let private both folder =
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    let sources = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith)
    let prepared =
        TestAdapter.prepare catalog.Value assemblies sources |> Result.defaultWith (Diagnostics.text >> failwith)
    let quick =
        Assembled.tests id "Tests" folder none false sources
        |> Option.defaultWith (fun () -> failwith "refused")
        |> fun (image, _, _) -> image
        |> started
    let described (root: TestAdapter.Root) =
        let start, finish = root.Range.Start, root.Range.End
        root.Id, root.Path, [ start.Offset; start.Line; start.Column; finish.Offset; finish.Line; finish.Column ]
    let read (node: JsonNode) = [
        for item in node.AsArray() ->
            item["id"].GetValue<string>(),
            item["path"].GetValue<string>(),
            [ for number in item["range"].AsArray() -> number.GetValue<int>() ]
    ]
    let known = JsonNode.Parse(quick [])
    let theirs = read known["roots"]
    let sorted items = List.sort items
    Assert.Equal<(string * string * int list) list>(prepared.Roots |> List.map described |> sorted, sorted theirs)
    Assert.Equal<(string * string * int list) list>(
        prepared.Unused |> List.map described |> sorted,
        sorted (read known["unused"])
    )
    let numbers = theirs |> List.mapi (fun index (id, _, _) -> id, int64 index) |> dict
    let answers = List<string>()
    let different = List<string>()
    for root in prepared.Roots do
        let slow = TestAdapter.image prepared root |> Result.defaultWith (String.concat "\n" >> failwith) |> started
        let same words =
            let ours, theirs = slow words, quick (numbers[root.Id] :: words)
            if ours <> theirs then different.Add $"{root.Id} %A{words}\nF#:  {ours}\nElm: {theirs}"
            answers.Add ours
            JsonNode.Parse ours
        let found = same [ 0L ]
        for leaf in found["leaves"].AsArray() do
            let index = int64 (leaf["index"].GetValue<int>())
            let isFuzz = if leaf["fuzz"].GetValue<bool>() then 1L else 0L
            for seed in [ 1L; 77L ] do
                same [ 1L; index; seed; 40L; isFuzz ] |> ignore
    if different.Count > 0 then
        let first = different |> Seq.truncate 8 |> String.concat "\n"
        failwith $"{different.Count} of {answers.Count} answers differ\n{first}"
    List.ofSeq answers

[<Theory>]
[<InlineData "templates/app">]
[<InlineData "examples/protocol">]
let ``the tests of a project give the same`` (folder: string) = Assert.NotEmpty(both (Path.Combine(root, folder)))

/// One of each kind, among them those that fail, and those that never run.
let private kinds =
    """module Kinds exposing (all, only, many, helper, notTests)

import Dict
import Expect
import Fuzz
import Test exposing (Test)


all : Test
all =
    Test.describe "every \"kind\""
        [ Test.test "right" (\_ -> Expect.equal 3 (1 + 2))
        , Test.test "wrong" (\_ -> Expect.equal [ "a" ] [ "b", "\\" ])
        , Test.todo "later"
        , Test.skip (Test.test "skipped" (\_ -> Expect.fail "never"))
        , Test.fuzz (Fuzz.list Fuzz.int) "short lists" (\items -> Expect.lessThan 3 (List.length items))
        , Test.fuzz2 Fuzz.string Fuzz.float "two" (\_ rate -> Expect.within (Expect.Absolute 0.1) rate rate)
        , Test.fuzz (Fuzz.intRange 5 900) "never small" (\number -> Expect.atLeast 5 number)
        , nested 2
        ]


only : Test
only =
    Test.describe "some"
        [ Test.test "left out" (\_ -> Expect.pass)
        , Test.only (Test.test "chosen" (\_ -> Expect.pass))
        ]


many : List Test
many =
    [ Test.test "in a list" (\_ -> Expect.pass) ]


helper : Int -> Test
helper number =
    Test.test (String.fromInt number) (\_ -> Expect.equal number 2)


nested : Int -> Test
nested depth =
    if depth == 0 then
        helper 2

    else
        Test.describe ("deeper " ++ String.fromInt depth) [ nested (depth - 1) ]


hidden : Test
hidden =
    Test.test "hidden" (\_ -> Expect.pass)


used : Dict.Dict Int Test
used =
    Dict.singleton 1 hidden


notTests : Int
notTests =
    3
"""

/// A project with these files.
let private made (files: (string * string) list) work =
    let folder = Directory.CreateTempSubdirectory "dotelm-suites-"
    try
        folder.CreateSubdirectory "src" |> ignore
        for path, text in files do
            let path = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        work folder.FullName
    finally
        folder.Delete true

[<Fact>]
let ``every kind of test gives the same, and so do those that never run`` () =
    let more =
        "module Deep.More exposing (..)\n\nimport Expect\nimport Test\n\n\n"
        + "suite =\n    Test.test \"more\" (\\_ -> Expect.pass)\n"
    let answers = made [ "tests/Kinds.elm", kinds; "tests/Deep/More.elm", more ] both
    for expected in [ "V001"; "V002"; "V005"; "Q004" ] do
        Assert.Contains(answers, fun answer -> answer.Contains expected)

/// The first stops while it is made, the second while it runs, and the third is a snapshot.
let private faults =
    """module Faults exposing (..)

import Expect
import Test exposing (Test)


broken : Test
broken =
    Debug.todo "not made"


stops : Test
stops =
    Test.describe "group"
        [ Test.test "stops" (\_ -> Debug.todo "not run")
        , Test.test "goes on" (\_ -> Expect.pass)
        ]


right : Test
right =
    Test.test "right" (\_ -> Expect.equal 1 1)
"""

/// All that a report says, apart from which program it was that ran, and what called the function that stopped: .NET
/// merges some of those.
let private reported (report: Verification.Report) = [
    yield!
        report.Results
        |> List.sortBy _.Diagnostic.Id
        |> List.map (fun item -> RegularExpressions.Regex.Replace($"%A{item}", @", from [^)]*\)", ")"))
    yield $"%A{report.Work}"
    yield $"%A{report.RequestError}"
    yield $"{report.SourceFingerprint}"
]

/// Nothing that the compiler in Elm makes may be left to the other one here.
let private withQuick folder selection =
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    let refused _ = failwith "refused"
    TestSuite.runQuick none assemblies refused folder (TestSurroundings.current ()) selection Verification.defaults

[<Fact>]
let ``a run of the tests says the same`` () =
    made [ "tests/Kinds.elm", kinds; "tests/Faults.elm", faults ] (fun folder ->
        for selection in [ None; Some "Faults"; Some "Faults.stops"; Some "Faults.right/right"; Some "" ] do
            let slow =
                TestSuite.run
                    catalog.Value
                    assemblies
                    (TestSurroundings.current ())
                    folder
                    selection
                    Verification.defaults
            let quick = reported (withQuick folder selection)
            let different =
                List.except quick (reported slow)
                @ [ "--- and with the compiler in Elm:" ]
                @ List.except (reported slow) quick
            if different.Length > 1 then failwith (String.Join("\n", $"{selection}" :: different)))

let private few =
    "module Few exposing (..)\n\nimport Expect\nimport Test\n\n\n"
    + "suite =\n    Test.test \"few\" (\\_ -> Expect.equal 3 (1 + 1))\n"

/// What the short way for a first check says of a project with these files, if it is for that project at all.
let private withoutRules files work =
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    made (("tests/Few.elm", few) :: files) (fun folder ->
        TestSuite.alone none assemblies folder true (TestSuite.nothingPassed ()) (TestSurroundings.current ())
        |> Option.map fst
        |> work folder)

[<Fact>]
let ``a project with tests only is checked the same without the compiler in F#`` () =
    withoutRules
        [ "src/Half.elm", "module Half exposing (half)\n\n\nhalf number =\n    number // 2\n" ]
        (fun folder quick ->
            let checker = Everything.Checker(folder, catalog.Value, assemblies, TestSurroundings.current ())
            let sources = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith)
            let slow = checker.Check sources
            let quick = Everything.withTests quick.Value
            Assert.Contains("NOT OK: 1 problem.", Everything.text slow)
            Assert.Equal(Everything.text slow, Everything.text quick)
            Assert.Equal(Everything.exitCode slow, Everything.exitCode quick))

[<Theory>]
[<InlineData("src/Half.elm", "half : Int -> Int\nhalf number =\n    requires number > 0\n    number // 2", "NOT OK")>]
[<InlineData("src/Half.elm",
             "half : Int -> Int\nhalf number =\n    ensures result == number // 2\n    number // 2",
             "rule")>]
[<InlineData("tests/Half.elm", "half : Int -> Bool\nhalf number =\n    number // 2 < 5000000000000000000", "rule")>]
[<InlineData("tests/Half.elm", "half number =\n    number // 2 == number", "rule")>]
[<InlineData("checks/Half.elm", "half : Bool\nhalf =\n    4 // 2 == 2", "rule")>]
[<InlineData("src/Half.elm", "half : Int -> Int\nhalf number =\n    number + \"2\"", "error T001")>]
let ``a project with rules or errors is left to the whole check`` (path: string, text: string, says: string) =
    withoutRules [ path, $"module Half exposing (half)\n\n\n{text}\n" ] (fun folder quick ->
        let checker = Everything.Checker(folder, catalog.Value, assemblies, TestSurroundings.current ())
        let sources = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith)
        Assert.Contains(says, Everything.text (checker.Check sources))
        Assert.True quick.IsNone)

/// Its `Main` needs a runner that is not here.
[<Fact>]
let ``the tests of elm/core give the same`` () =
    let from = Path.Combine(root, "vendor/elm-core/tests/tests/Test")
    let files = [
        for path in Directory.GetFiles(from, "*.elm") -> "tests/Test/" + Path.GetFileName path, File.ReadAllText path
    ]
    Assert.True((made files both).Length > 100)

[<Fact>]
let ``the signatures of the changed test library are of its files`` () =
    let folder = Path.Combine(root, "src/DotElm.Cli/verification/tests")
    let signatures = File.ReadAllText(Path.Combine(folder, "elm-explorations-test.txt"))
    for name in [ "Fuzz"; "DotElm" ] do
        let text = File.ReadAllBytes(Path.Combine(folder, "Test", name + ".elm"))
        let hash = Convert.ToHexStringLower(Security.Cryptography.SHA256.HashData text)
        Assert.Contains($"module Test.{name} {hash}\n", signatures)

/// The library's own file, and the same with calls that tell how far a test is.
[<Fact>]
let ``the test library only differs in what it tells`` () =
    let isComment (line: string) = line.TrimStart().StartsWith "--"
    let lines path = File.ReadAllLines(Path.Combine(root, path)) |> List.ofArray |> List.filter (isComment >> not)
    let told = [
        for line in lines "src/DotElm.Cli/verification/tests/Test/Fuzz.elm" ->
            line.Replace(
                "Elm.Kernel.Test.shrinkStep (Lazy.List.headAndTail branches)",
                "Lazy.List.headAndTail branches"
            )
    ]
    let rec added own told =
        match own, told with
        | first :: own, line :: told when first = line -> added own told
        | _, line :: told -> (line: string) :: added own told
        | [], [] -> []
        | missing, [] -> failwith $"{missing.Length} lines are not there"
    let kept (line: string) =
        line.Trim() <> "" && not (List.contains (line.Trim()) [ "let"; "in"; "_ ="; "found"; "found =" ])
    let indented = lines "vendor/elm-explorations-test/src/Test/Fuzz.elm" |> List.map _.TrimStart()
    Assert.Equal<string list>(
        [
            "import Elm.Kernel.Test"
            "Elm.Kernel.Test.sample value"
            "Elm.Kernel.Test.phase \"shrinking\""
            "Elm.Kernel.Test.phase \"generation\""
        ],
        added indented (told |> List.map _.TrimStart()) |> List.filter kept |> List.map _.Trim()
    )
