/// `deriving Library` in a type: the library's function runs while the project is compiled, and writes code.
module DotElm.Tests.DerivingTests

open System.IO
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private fixture name = File.ReadAllText(Path.Combine(root, "tests/DotElm.Tests/fixtures/deriving", name + ".elm"))

let private show = source "Show" (fixture "Show")

let private lineWith libraries =
    """module Line exposing (Line)


type alias Line =
    deriving """
    + libraries
    + """
    invariant { count } -> count >= 1
    { name : String, count : Int }
"""

/// A library whose function is written here.
let private library (body: string) =
    source
        "Library"
        ("module Library exposing (derive)\n\nimport Derive\n\n\n"
         + $"derive : Derive.Type -> Result String String\nderive described =\n    {body}\n")

let private mistakes sources =
    errorsOf sources |> List.map (fun error -> error.Code, error.Range.Start.Line, error.Found)

/// The program that a library's function is run by gives the same as the compiled program.
[<Fact>]
let ``the compiler works out what a program does`` () =
    let sums = source "Sums" (fixture "Sums")
    let compiled, _ = (Generated.running [ sums ]).Value("Sums", "main")
    Assert.Equal(string compiled, said own [ sums ] "evaluated Sums.main")

[<Fact>]
let ``what a library writes can be used like any other code`` () =
    let main =
        source
            "Main"
            ("module Main exposing (..)\n\nimport Line\n\n\nshown : String\nshown =\n"
             + "    case Line.lineFrom \"bolt\" 3 of\n        Ok line ->\n            Line.lineShown line\n\n"
             + "        Err reason ->\n            reason\n")
    Assert.Empty(errorsOf [ show; source "Line" (lineWith "Show"); main ])
    Assert.Equal("bolt 3", said own [ show; source "Line" (lineWith "Show"); main ] "evaluated Main.shown")

[<Theory>]
[<InlineData("Err described.name", "Line")>]
[<InlineData("Ok \"wrong = = 1\"", "code with a mistake: expected expression, found '='")>]
[<InlineData("endless described", "it takes too many steps")>]
[<InlineData("Ok (String.fromInt (deep 1000000))", "it calls itself too deeply")>]
[<InlineData("Ok (String.fromFloat (sin 1))", "Basics.sin can't be used while a project is compiled")>]
let ``a library that gives no code is told where it is named`` (body: string) (found: string) =
    let endless =
        "\n\nendless : Derive.Type -> Result String String\nendless described =\n    endless described\n"
        + "\n\ndeep : Int -> Int\ndeep n =\n    if n == 0 then\n        0\n\n    else\n        1 + deep (n - 1)\n"
    let written = library body
    let library = { written with Text = written.Text + endless }
    Assert.Equal<(string * int * string) list>(
        [ "D001", 5, found ],
        mistakes [ library; source "Line" (lineWith "Library") ]
    )

[<Fact>]
let ``a library has to be there`` () =
    Assert.Equal<(string * int * string) list>(
        [ "D001", 5, "no module Nowhere" ],
        mistakes [ source "Line" (lineWith "Nowhere") ]
    )

[<Fact>]
let ``a mistake in what a library writes is told where it is named`` () =
    let library = library "Ok \"one : Int\\none =\\n    \\\"text\\\"\""
    let found = mistakes [ library; source "Line" (lineWith "Library") ]
    Assert.Equal<(string * int) list>([ "T001", 5 ], found |> List.map (fun (code, line, _) -> code, line))
    Assert.All(found, fun (_, _, text) -> Assert.Contains("in the code that Library writes", text))

/// A library can't leave out a rule unseen: its code is proved like any other.
[<Theory>]
[<InlineData("if count >= 1 then Ok { name = name, count = count } else Err \\\"\\\"", true)>]
[<InlineData("Ok { name = name, count = count }", false)>]
let ``what a library writes has to keep the rules`` (body: string) isKept =
    let library = library $"Ok \"lineFrom : String -> Int -> Result String Line\\nlineFrom name count =\\n    {body}\""
    let report = Proofs.run [ library; source "Line" (lineWith "Library") ]
    let found = report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith "lineFrom/")
    Assert.NotEmpty found
    Assert.True((found |> List.forall (fun one -> one.Verdict = Checks.Verdict.Proved)) = isKept, Checks.text report)

/// The same for a reader, which can be wrong in more ways.
[<Theory>]
[<InlineData("Decoder Line", "one |> Json.checked", true)>]
[<InlineData("Decoder Line", "loose |> Json.checked", false)>]
[<InlineData("Decoder Line", "Decode.map (\\\\count -> { name = \\\"\\\", count = count }) Decode.int", false)>]
[<InlineData("Decoder Line", "Decode.map (\\\\line -> { line | count = 0 }) (Json.checked one)", false)>]
[<InlineData("Decoder Line", "Decode.oneOf [ Json.checked one, Json.checked loose ]", false)>]
[<InlineData("Decoder (List Line)", "Decode.list (Json.checked one)", true)>]
[<InlineData("Decoder (List Line)", "Decode.list (Json.checked loose)", false)>]
let ``a reader that a library writes has to keep the rules`` (kind: string) (body: string) isKept =
    let made name test =
        $"{name} : Decoder (Result String {{ name : String, count : Int }})\\n{name} =\\n    "
        + "Decode.map2 (\\\\name count -> "
        + $"if {test} then Ok {{ name = name, count = count }} else Err \\\"\\\") Decode.string Decode.int\\n\\n\\n"
    let library =
        "Ok \"import Json\\nimport Json.Decode as Decode exposing (Decoder)\\n\\n\\n"
        + made "one" "count >= 1"
        + made "loose" "count >= 0"
        + $"read : {kind}\\nread =\\n    {body}\""
        |> library
    let report = Proofs.run [ library; source "Line" (lineWith "Library") ]
    let found = report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith "read/")
    Assert.NotEmpty found
    Assert.True((found |> List.forall (fun one -> one.Verdict = Checks.Verdict.Proved)) = isKept, Checks.text report)

/// A type that is written out says nothing of the rule, so the place that needs the rule is refused.
[<Fact>]
let ``a reader without the name of the type is asked where it is used`` () =
    let library =
        "Ok \"import Json.Decode\\n\\n\\nread =\\n"
        + "    Json.Decode.map (\\\\count -> { name = \\\"\\\", count = count }) Json.Decode.int\""
        |> library
    let main =
        source
            "Main"
            ("module Main exposing (..)\n\nimport Json.Decode exposing (Decoder)\nimport Line\n\n\n"
             + "lines : Decoder Line.Line\nlines =\n    Line.read\n")
    let line = (lineWith "Library").Replace("exposing (Line)", "exposing (..)")
    let report = Proofs.run [ library; source "Line" line; main ]
    Assert.True(
        report.Answers
        |> List.exists (fun one -> one.Property.Name.StartsWith "lines/" && one.Verdict = Checks.Verdict.Refused),
        Checks.text report
    )

let private shop =
    source
        "Shop"
        """module Shop exposing (Line, Span, Payment(..), Order)

import Dict exposing (Dict)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Span =
    deriving Json
    invariant { from, to } -> from <= to
    { from : Int, to : Int }


type Payment =
    deriving Json
    | Cash
    | Card String
    | Split Int Payment


type alias Order =
    deriving Json
    { id : Int
    , note : Maybe String
    , payment : Payment
    , prices : Dict String Float
    , at : ( Int, Bool )
    , codes : List Int
    }
"""

let private good =
    """{"id":7,"payment":{"split":[2,{"card":"12"}]},"prices":{"bolt":1.5},"at":[1,true],"codes":[1,2]}"""

/// Written again, or the end of what is told about it.
[<Theory>]
[<InlineData("",
             "",
             """{"id":7,"note":null,"payment":{"split":[2,{"card":"12"}]},"""
             + """"prices":{"bolt":1.5},"at":[1,true],"codes":[1,2]}""")>]
[<InlineData("card", "cheque", "json.payment.split[1]")>]
[<InlineData("card", "cheque", "Expecting one of: cash, card, split")>]
[<InlineData("1.5", "true", "json.prices.bolt")>]
[<InlineData("[1,2]", "[1,\"x\"]", "json.codes[1]")>]
[<InlineData("\"id\":7,", "", "Expecting an OBJECT with a field named `id`")>]
let ``Json reads and writes a type`` (from: string) (into: string) (expected: string) =
    let text = if from = "" then good else good.Replace(from, into)
    let quoted = text.Replace("\"", "\\\"")
    let main =
        source
            "Main"
            ("module Main exposing (..)\n\nimport Json\nimport Shop\n\n\nit : String\nit =\n"
             + $"    case Json.read Shop.orderFromJson \"{quoted}\" of\n"
             + "        Ok order ->\n            Json.write Shop.orderToJson order\n\n"
             + "        Err reason ->\n            reason\n")
    let found, _ = (Generated.running [ shop; main ]).Value("Main", "it")
    Assert.Contains(expected, string found)

let private allProblems =
    """module Main exposing (..)

import Json
import Json.Decode exposing (Decoder)
import Shop


told : Decoder a -> Decoder (List Json.Problem) -> String -> String
told decoder problems text =
    case Json.readAll decoder problems text of
        Ok _ ->
            "right"

        Err found ->
            found |> List.map Json.shown |> String.join "; "


it : String
it =
    told Shop.NAMEFromJson Shop.NAMEProblems "TEXT"
"""

/// Every problem with its place, and nothing about a rule whose field can't be read at all.
[<Theory>]
[<InlineData("line", """{"name":"bolt","count":1}""", "right")>]
[<InlineData("line", """{"name":"bolt","count":0}""", "count: count >= 1")>]
[<InlineData("line", """{"name":4,"count":0}""", "name: Expecting a STRING; count: count >= 1")>]
[<InlineData("line", """{"count":"x"}""", "name: is missing; count: Expecting an INT")>]
[<InlineData("span", """{"from":5,"to":3}""", "from <= to")>]
[<InlineData("span", """{"from":5}""", "to: is missing")>]
[<InlineData("order",
             """{"id":"x","note":3,"payment":"cash","prices":{"bolt":true},"at":[1,true],"codes":[]}""",
             "id: Expecting an INT; note: Expecting a STRING; prices.bolt: Expecting a FLOAT")>]
[<InlineData("order",
             """{"id":1,"payment":{"split":[2,{"cheque":"1"}]},"prices":{},"at":[1],"codes":[1,"x"]}""",
             "payment.split[1]: Expecting one of: cash, card, split; at[1]: is missing; codes[1]: Expecting an INT")>]
[<InlineData("order", """{"id":1,"note":null,"payment":"cash","prices":{},"at":[1,true],"codes":[]}""", "right")>]
let ``Json tells every problem with its place`` (name: string) (text: string) (expected: string) =
    let main = source "Main" (allProblems.Replace("NAME", name).Replace("TEXT", text.Replace("\"", "\\\"")))
    let found, _ = (Generated.running [ shop; main ]).Value("Main", "it")
    Assert.Equal(expected, string found)

/// The rule is the same one that the rest of the project has.
[<Fact>]
let ``Json refuses what breaks a rule`` () =
    let main =
        source
            "Main"
            ("module Main exposing (..)\n\nimport Json\nimport Shop\n\n\nit : Result String Shop.Line\nit =\n"
             + "    Json.read Shop.lineFromJson \"{\\\"name\\\":\\\"bolt\\\",\\\"count\\\":0}\"\n")
    let shown = (Generated.running [ shop; main ]).Show("Main", "it")
    Assert.StartsWith("Err", shown)
    Assert.Contains("count >= 1", shown)

[<Theory>]
[<InlineData("{ go : Int -> Int }", "the field go has a function, which can't be written as JSON")>]
[<InlineData("{ at : { x : Int } }", "the field at has a record without a name of its own")>]
[<InlineData("{ at : Result String Int }",
             "the field at has a type that has other types in it, which JSON can't be written for")>]
let ``Json says what it can't write`` (fields: string) (reason: string) =
    let text = $"module Line exposing (..)\n\n\ntype alias Line =\n    deriving Json\n    {fields}\n"
    Assert.Equal<(string * int * string) list>([ "D001", 5, reason ], mistakes [ source "Line" text ])

/// What `dotelm derived` shows.
[<Fact>]
let ``the code that is written can be seen`` () =
    let expected =
        [
            "-- Shop.Line, written by Json"
            ""
            ""
            "lineFrom : String -> Int -> Result String Line"
            "lineFrom name count ="
            "    if not (count >= 1) then"
            "        Err \"count >= 1\""
            ""
            "    else"
            "        Ok { name = name, count = count }"
            ""
        ]
        |> String.concat "\n"
    Assert.StartsWith(expected, said own [ shop ] "derived Line")
    Assert.Equal(said own [ shop ] "derived Line", said own [ shop ] "derived Shop.Line")

/// The library that docs/deriving.md shows.
[<Fact>]
let ``the example in the documentation works`` () =
    let page = File.ReadAllText(Path.Combine(root, "docs/deriving.md"))
    let start = page.IndexOf "module Names"
    let names = source "Names" (page.Substring(start, page.IndexOf("```", start) - start))
    let expected =
        "-- Line.Line, written by Names\n\n\nnamesLine : List String\nnamesLine =\n    [ \"name\", \"count\" ]\n"
    Assert.Equal(expected, said own [ names; source "Line" (lineWith "Names") ] "derived")
