/// What `prove --why` says of rules that were proved, and of others.
module DotElm.Tests.WhyTests

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open Xunit
open DotElm.Cli
open DotElm.Tests.Libraries

let private source =
    """module Main exposing (..)

import Json
import Json.Decode as Decode


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


half : Int -> Int
half number =
    requires number >= 0
    ensures result * 2 <= number
    number // 2


callsHalf : Int -> Int
callsHalf number =
    if number > 10 then
        half (number - 20)

    else
        0


readText : String -> Result Decode.Error Line
readText text =
    Decode.decodeString (Decode.map (\line -> { line | count = max 1 (line.count * 2) }) lineFromJson) text


first : ( Maybe Line, List Line ) -> { text : String, big : Bool } -> Line
first pair { text, big } =
    case pair of
        ( Just line, _ ) ->
            { line | count = line.count - 1 }

        ( Nothing, line :: _ ) ->
            line

        ( Nothing, [] ) ->
            { name = text, count = 1 }


inCase : Maybe Int -> Bool -> Line
inCase found isBig =
    case found of
        Just count ->
            if isBig && count > -5 then
                one { name = "", count = count }

            else
                { name = "", count = 1 }

        Nothing ->
            { name = "", count = 1 }


one : Line -> Line
one line =
    line
"""

let private sources = [ DotElm.Tests.Libraries.source "Main" source ]

let private inFolder (work: string -> 'result) =
    let folder = Directory.CreateTempSubdirectory "dotelm-why-"
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder.FullName, "src", "Main.elm"), source)
        quickCompiler.Force() |> ignore
        work folder.FullName
    finally
        folder.Delete true

let private explained name =
    inFolder (fun folder ->
        Proving.explain (TestSurroundings.current ()) folder own sources name
        |> Host.run
        |> Result.defaultWith failwith
        |> Result.defaultWith (Diagnostics.text >> failwith))

let private told name = explained name |> snd |> Why.text false

[<Fact>]
let ``a rule that is false says what was known, asked and tried`` () =
    let expected =
        """
src/Main.elm:23:9: callsHalf/requires1 of Main.half
  Known
    number > 10
    argument1 = number - 20
  Asked
    argument1 >= 0
  Tried
    writing the calls out in place: z3 found it false for number = 19
"""
    Assert.Equal(expected, told "callsHalf")

/// What the names around a place mean is known there, and so is what the branch says.
[<Fact>]
let ``what is known is said in the words of the source`` () =
    let text = told "inCase"
    Assert.Contains("    found is Just count\n    isBig\n    count > -5\n", text)
    let text = told "first"
    Assert.Contains("result = Main.first pair argument2", text)
    Assert.DoesNotContain("True &&", text)
    Assert.DoesNotContain("$", text)

[<Fact>]
let ``a rule that z3 was not asked about says why`` () =
    let text = told "readText"
    Assert.Contains("result is Ok item\n  Asked\n    `count >= 1` of item\n", text)
    Assert.Contains("not asked: foreign function Elm.Kernel.Json.", text)
    Assert.Contains("following the value back to where it is made: it uses Basics.mul, which can fault", text)

[<Fact>]
let ``what is proved is told when nothing is open`` () =
    let report, conditions = explained "Main.half"
    Assert.All(report.Answers, (fun answer -> Assert.Equal(Checks.Verdict.Proved, answer.Verdict)))
    Assert.Contains("result * 2 <= number", Why.text false conditions)

[<Fact>]
let ``one rule can be named, and another name has none`` () =
    let report, conditions = explained "callsHalf/requires1 of Main.half"
    Assert.Equal((1, 1), (report.Answers.Length, conditions.Length))
    let report, _ = explained "calls"
    Assert.Empty report.Answers

/// To ask about it may not change what is said of it.
[<Fact>]
let ``the answers are those of prove`` () =
    let all =
        inFolder (fun folder ->
            Proving.prove (Proving.Known []) (TestSurroundings.current ()) folder own sources
            |> Host.run
            |> Result.defaultWith failwith
            |> Result.defaultWith (Diagnostics.text >> failwith))
    for name in [ "callsHalf"; "first"; "readText"; "inCase"; "half" ] do
        let report, _ = explained name
        let same = all.Answers |> List.filter (fun answer -> Why.isAbout name answer.Property)
        Assert.NotEmpty same
        Assert.Equal<Checks.Answer list>(same, report.Answers)

let private verdictsOf (answer: string) =
    answer.Split '\n' |> Array.filter (fun line -> line = "sat" || line = "unsat" || line = "unknown") |> List.ofArray

/// The text that --z3 shows is all of the question.
[<Fact>]
let ``z3 by itself answers a question as it was answered`` () =
    let questions = [
        for name in [ "callsHalf"; "first" ] do
            for condition in explained name |> snd do
                yield! condition.Tries |> List.collect _.Questions
    ]
    Assert.NotEmpty questions
    let z3 = Solver.findZ3 (TestSurroundings.current ()).Z3
    for script, answer in questions do
        let start = ProcessStartInfo(z3, "-in", RedirectStandardInput = true, RedirectStandardOutput = true)
        use running = Process.Start start
        running.StandardInput.Write script
        running.StandardInput.Close()
        Assert.Equal<string list>(verdictsOf answer, verdictsOf (running.StandardOutput.ReadToEnd().Replace("\r", "")))

[<Fact>]
let ``the fields have what the text has, and the questions only when asked for`` () =
    let conditions = explained "callsHalf" |> snd
    let fields withQuestions = JsonDocument.Parse((Why.json withQuestions conditions).ToJsonString()).RootElement[0]
    let attempt (element: JsonElement) = (element.GetProperty "tried")[0]
    let short = fields false
    Assert.Equal("argument1 >= 0", ((short.GetProperty "ends")[0]).GetProperty("asked").GetString())
    Assert.False(attempt short |> _.TryGetProperty("questions") |> fst)
    Assert.True(attempt (fields true) |> _.TryGetProperty("questions") |> fst)

[<Fact>]
let ``the list has a line for each definition with a rule`` () =
    let report =
        inFolder (fun folder ->
            Proving.prove (Proving.Known []) (TestSurroundings.current ()) folder own sources
            |> Host.run
            |> Result.defaultWith failwith
            |> Result.defaultWith (Diagnostics.text >> failwith))
    let lines = (Why.list report).Split('\n', StringSplitOptions.RemoveEmptyEntries)
    let standing = [
        for line in lines -> line.Split(' ', 3, StringSplitOptions.RemoveEmptyEntries)[..1] |> List.ofArray
    ]
    Assert.Contains([ "false"; "Main.callsHalf" ], standing)
    Assert.Contains([ "proved"; "Main.half" ], standing)
    Assert.Contains([ "tested"; "Main.readText" ], standing)
