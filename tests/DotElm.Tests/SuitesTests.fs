/// The tests of a project run in one program, and the test library is the one whose signatures are written down.
module DotElm.Tests.SuitesTests

open System
open System.IO
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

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

[<Fact>]
let ``every kind of test runs, and those that never run are told`` () =
    let more =
        "module Deep.More exposing (..)\n\nimport Expect\nimport Test\n\n\n"
        + "suite =\n    Test.test \"more\" (\\_ -> Expect.pass)\n"
    let codes kinds =
        made [ "tests/Kinds.elm", kinds; "tests/Deep/More.elm", more ] (fun folder ->
            let code, output, errors = VerificationTests.invoke [ "test"; "--project"; folder; "--format"; "json" ]
            Assert.True((code = 1), output + errors)
            Set.ofList [
                for expected in [ "V001"; "V002"; "V005"; "V006"; "V011"; "Q004" ] do
                    if output.Contains expected then expected
            ])
    // One focused test leaves out all others of the project.
    Assert.Equal<Set<string>>(Set.ofList [ "V001"; "V006"; "V011" ], codes kinds)
    let unfocused =
        kinds.Replace(
            "Test.only (Test.test \"chosen\" (\\_ -> Expect.pass))",
            "Test.test \"chosen\" (\\_ -> Expect.pass)"
        )
    Assert.NotEqual<string>(kinds, unfocused)
    Assert.Equal<Set<string>>(Set.ofList [ "V001"; "V002"; "V005"; "V006"; "V011"; "Q004" ], codes unfocused)

/// Its `Main` needs a runner that is not here.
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
