/// Text functions of elm/core that a proof takes as giving any value of their type.
module DotElm.Tests.AnyResultTests

open System
open System.IO
open System.Text.Json
open DotElm.Cli
open DotElm.Core
open Xunit

let private invoke arguments =
    let code, output, errors = Screen.capture (fun () -> Program.main (List.toArray arguments))
    code, output, errors

let private answers (code: string) =
    let folder = Directory.CreateTempSubdirectory "dotelm-any-"
    try
        for path, text in
            [ "src/Main.elm", "module Main exposing (one)\n\n\none : Int\none =\n    1\n"; "checks/Rules.elm", code ] do
            let path = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        let _, output, errors = invoke [ "prove"; "--project"; folder.FullName; "--full"; "--format"; "json" ]
        Assert.True((errors = ""), errors)
        output
    finally
        folder.Delete true

let private rules =
    """module Rules exposing (..)


small : Int -> Int
small number =
    requires number >= 0 && number < 100
    ensures result <= 100
    number + 1


provedGuarded : String -> Bool
provedGuarded text =
    case String.toInt text of
        Just number ->
            if number >= 0 && number < 100 then
                small number <= 100

            else
                True

        Nothing ->
            True


provedSame : String -> Bool
provedSame text =
    String.toInt text == String.toInt text


provedEither : String -> Bool
provedEither text =
    (if String.contains "a" text then 1 else 2) + (if String.length text > 3 then 1 else 2) <= 4


openNumber : String -> Bool
openNumber text =
    String.toInt text /= Just 7301


openOverflow : String -> Bool
openOverflow text =
    case String.toInt text of
        Just number ->
            number + 1 > number

        Nothing ->
            True


openTwo : String -> String -> Bool
openTwo one other =
    String.toInt one == String.toInt other


openWhich : String -> Bool
openWhich text =
    String.startsWith "zq" text == String.endsWith "zq" text


openText : String -> Bool
openText text =
    not (String.startsWith "zq7301" text) && not (String.endsWith "zq7301" text)


openRequires : String -> Bool
openRequires text =
    case String.toInt text of
        Just number ->
            number < 7301 || number > 7301 || small number >= 0

        Nothing ->
            True
"""

[<Fact>]
let ``a rule is proved only when it holds for every value a text function could give`` () =
    use found = JsonDocument.Parse(answers rules)
    let proved = [
        for item in found.RootElement.GetProperty("diagnostics").EnumerateArray() do
            match item.GetProperty("code").GetString() with
            | "Q001"
            | "Q007" -> item.GetProperty("id").GetString().Split(':', 4)[3]
            | code ->
                // Shown to be wrong, tested or not checked, and never called a bug of the prover.
                Assert.Contains(code, [ "Q002"; "Q004"; "Q006" ])
    ]
    Assert.Equal<string list>(
        [ "provedEither"; "provedGuarded"; "provedGuarded/requires1 of Rules.small"; "provedSame"; "small/ensures1" ],
        List.sort proved
    )

/// 64-bit numbers end somewhere, also when they were typed in.
[<Fact>]
let ``a mistake with a typed-in number is shown with the text that causes it`` () =
    let found =
        answers
            """module Rules exposing (next)


next : String -> Bool
next text =
    case String.toInt text of
        Just number ->
            number + 1 > number

        Nothing ->
            True
"""
    Assert.Contains("Q002", found)
    Assert.Contains("9223372036854775807", found)

/// A call in a library cannot be changed there, so the place is the call in the project.
[<Fact>]
let ``what a proof does not know is reported in the project and not in a library`` () =
    let found =
        answers
            """module Rules exposing (next)


half : Int -> Int
half number =
    requires number >= 0
    number // 2


next : Int -> Int -> Int
next one other =
    if compare one other == GT then
        half one

    else
        0
"""
    Assert.DoesNotContain("Basics.elm", found)

/// Proofs rely on it that these never fail and give the same answer again.
[<Fact>]
let ``the functions that a proof takes as giving any value never fail`` () =
    let texts = [ ""; "-"; "+"; "7"; "-0"; String('9', 400); "\000"; "é"; "\uD800"; "a\uDC00b"; " 1"; "1 "; "0x1"; "١" ]
    for text in texts do
        Assert.Equal(Strings.ToInt(text).ToString(), Strings.ToInt(text).ToString())
        Assert.True(Strings.Length text >= 0L)
        for part in texts do
            for test in [ Strings.Contains; Strings.StartsWith; Strings.EndsWith ] do
                Assert.Equal(test (part, text), test (part, text))
