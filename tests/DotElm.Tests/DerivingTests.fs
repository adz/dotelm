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
[<InlineData("Err (described.name ++ \"\\nAdd a field.\")", "Line")>]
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
    Assert.All(found, fun (_, _, text) -> Assert.EndsWith("in the code that Library writes for Line: `\"text\"`", text))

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

/// The whole message, as `dotelm check` shows it: the line of the type, and what was expected and found, with a hint.
let private toldOf types =
    let text =
        "module Line exposing (..)\n\nimport Dict exposing (Dict)\nimport Json\nimport Json.Decode as Decode\n\n\n"
        + types
        + "\n"
    errorsOf [ source "Line" text ]
    |> List.map (fun error -> error.Range.Start.Line - 7, $"{error.Expected} / {error.Found} / {error.Hint}")

let private general =
    "Use a List, a Maybe, a Dict with String keys, a pair, or a type of your own without variables that has the line "
    + "deriving Json."

[<Theory>]
[<InlineData("{ go : Int -> Int }",
             "a function in the field go of Line",
             "Use a type of your own that says which function it is, or take it out.")>]
[<InlineData("{ at : { x : Int, y : Maybe Int } }",
             "`{ x : Int, y : Maybe Int }` in the field at of Line",
             "Give this record a name, as a type alias with the line deriving Json, and use the name here.")>]
[<InlineData("{ at : Result String (List Int) }", "`Result String (List Int)` in the field at of Line", "")>]
[<InlineData("{ at : List (Result Int Int) }", "`Result Int Int` in the field at of Line", "")>]
[<InlineData("{ at : Dict Int String }",
             "`Dict Int String` in the field at of Line",
             "The keys in JSON are text. Use a Dict with String keys, or a List of pairs.")>]
[<InlineData("{ at : ( Int, Int, Bool ) }",
             "`( Int, Int, Bool )` in the field at of Line",
             "Use a pair, or a record that has a name and the line deriving Json.")>]
[<InlineData("{ at : () }", "`()` in the field at of Line", "Take it out, because () says nothing.")>]
[<InlineData("{ at : Maybe Char }", "`Char` in the field at of Line", "Use a String.")>]
let ``Json names the field and the type that it can't write`` (fields: string) (found: string) (hint: string) =
    let hint = if hint = "" then general else hint
    Assert.Equal<(int * string) list>(
        [ 2, $"a type that Json can write code for / {found} / {hint}" ],
        toldOf $"type alias Line =\n    deriving Json\n    {fields}"
    )

[<Theory>]
[<InlineData("type Line =\n    deriving Json\n    | Cash\n    | Paid (Result Int Int)",
             2,
             "a type that Json can write code for / `Result Int Int` in the case Paid of Line / ")>]
[<InlineData("type alias Page item =\n    deriving Json\n    { items : List item }",
             2,
             "a type that Json can write code for / the variable item in Page / "
             + "Write Page without variables, with the type that each stands for.")>]
[<InlineData("type alias Count =\n    deriving Json\n    Int",
             2,
             "a type that Json can write code for / Count, which is neither a record nor a type with cases / "
             + "Move the line deriving to one that is.")>]
[<InlineData("type alias Line =\n    deriving Yaml\n    { count : Int }",
             2,
             "a type that Yaml can write code for / no module Yaml / "
             + "Correct the name, or add the package that has it with `dotelm install`.")>]
[<InlineData("type Line\n    = Cash\n    | Paid Int\n    deriving Json",
             4,
             "deriving inside its type / 'deriving' / Write this line right below the = of the type. "
             + "A type with cases then begins each of them with |, also the first.")>]
[<InlineData("type alias Line =\n    { count : Int }\n    deriving Json",
             3,
             "deriving inside its type / 'deriving' / Write this line right below the = of the type. "
             + "A type with cases then begins each of them with |, also the first.")>]
[<InlineData("type Line\n    deriving Json\n    = Cash",
             2,
             "deriving inside its type / 'deriving' / Write this line right below the = of the type. "
             + "A type with cases then begins each of them with |, also the first.")>]
let ``a line deriving that can't be followed says why`` (types: string) (line: int) (told: string) =
    let told = if told.EndsWith " / " then told + general else told
    Assert.Equal<(int * string) list>([ line, told ], toldOf types)

[<Fact>]
let ``a rule for a type with cases is told`` () =
    let text =
        "module Line exposing (Line)\n\nimport Json\n\n\ntype Line =\n    deriving Json\n"
        + "    invariant line -> line == Cash\n    | Cash\n"
    let error = errorsOf [ source "Line" text ] |> List.exactlyOne
    Assert.Equal("a rule for Line, which has cases", error.Found)
    Assert.Equal("Give the rule to a record that is inside a case.", error.Hint)

/// Each of the three functions is used for each field, and that is still one mistake.
[<Fact>]
let ``a type without functions is told once, with the field`` () =
    Assert.Equal<(int * string) list>(
        [
            2,
            "functions of Json for Item, in the field first of Line"
            + " / no itemFromJson, itemProblems and itemToJson"
            + " / Add the line deriving Json to Item, which writes all of them,"
            + " or write itemFromJson, itemProblems and itemToJson for it."
        ],
        toldOf (
            "type alias Line =\n    deriving Json\n    { first : Item, others : List Item }\n\n\n"
            + "type alias Item =\n    { count : Int }"
        )
    )

[<Fact>]
let ``a type of another module without functions is told once`` () =
    Assert.Equal<(int * string) list>(
        [
            2,
            "functions of Json for Decode.Value, in the case Paid of Line"
            + " / no Decode.valueFromJson, Decode.valueProblems and Decode.valueToJson"
            + " / Add the line deriving Json to Decode.Value if it is yours. "
            + "If not, give the case Paid a type of your own."
        ],
        toldOf "type Line =\n    deriving Json\n    | Cash\n    | Paid Decode.Value"
    )

/// The rule stands in the written code too. The name is wrong once.
[<Fact>]
let ``a wrong name in a rule is told in the rule alone`` () =
    let types = "type alias Line =\n    deriving Json\n    invariant { count } -> cuont > 0\n    { count : Int }"
    Assert.Equal<int list>([ 3 ], toldOf types |> List.map fst)

[<Fact>]
let ``a function that is there already is told by its name`` () =
    let types =
        "type alias Line =\n    deriving Json\n    { count : Int }\n\n\nlineFromJson : Int\nlineFromJson =\n    1"
    let line, told = toldOf types |> List.exactlyOne
    Assert.Equal(2, line)
    Assert.Contains("duplicate 'lineFromJson', in the code that Json writes for Line", told)
    Assert.EndsWith("Rename yours, or take Json out of the line deriving of Line.", told)

/// A function written by hand has the wrong type. The line of the code names the field.
[<Fact>]
let ``a function that does not fit is told with the line that uses it`` () =
    let types =
        "type alias Line =\n    deriving Json\n    { item : Item }\n\n\ntype alias Item =\n    { count : Int }\n\n\n"
        + "itemFromJson =\n    Decode.int\n\n\nitemProblems =\n    Json.simple Decode.int\n\n\n"
        + "itemToJson item =\n    item.count |> Json.Encode.int"
    let line, told = toldOf types |> List.filter (fun (_, told) -> told.Contains "writes for") |> List.exactlyOne
    Assert.Equal(2, line)
    Assert.Contains("""in the code that Json writes for Line: `|> Json.and (Json.Decode.field "item" """, told)
    Assert.EndsWith("`dotelm derived Line` shows all of the code.", told)

/// A rule that can't be worked out is at fault itself, so nothing is said of functions that nobody wrote.
[<Theory>]
[<InlineData("modBy by count == 0",
             "the rule `modBy by count == 0` of Line to give True or False for all values",
             "F002: modBy 0 0; with count = 0, by = 0;")>]
[<InlineData("count + by > 0", "the rule `count + by > 0` of Line to give True or False for all values", "with ")>]
let ``a rule that can fault is told once, with the fields`` (rule: string) (expected: string) (found: string) =
    let report =
        Proofs.run [
            source
                "Line"
                ("module Line exposing (..)\n\nimport Json\n\n\ntype alias Line =\n    deriving Json\n"
                 + $"    invariant {{ count, by }} -> {rule}\n    {{ count : Int, by : Int }}\n")
        ]
    let answer =
        report.Answers |> List.filter (fun answer -> answer.Verdict <> Checks.Verdict.Proved) |> List.exactlyOne
    Assert.Equal(7, answer.Diagnostic.Range.Start.Line)
    Assert.Equal(expected, answer.Diagnostic.Expected)
    Assert.Contains(found, answer.Diagnostic.Found)
    Assert.DoesNotContain("lineFrom", answer.Diagnostic.Found)
    Assert.StartsWith("Test in the rule itself what the calculation needs", answer.Diagnostic.Hint)

/// What the hint says to do helps.
[<Theory>]
[<InlineData("by /= 0 && modBy by count == 0")>]
[<InlineData("count < 1000 && by < 1000 && count > 0 && by > 0 && count + by > 5")>]
let ``a rule that tests what it needs is proved`` (rule: string) =
    let report =
        Proofs.run [
            source
                "Line"
                ("module Line exposing (..)\n\nimport Json\n\n\ntype alias Line =\n    deriving Json\n"
                 + $"    invariant {{ count, by }} -> {rule}\n    {{ count : Int, by : Int }}\n")
        ]
    Assert.All(report.Answers, fun answer -> Assert.Equal(Checks.Verdict.Proved, answer.Verdict))

[<Fact>]
let ``a type that nothing is written for is told by the command`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-derived-"
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        let path = Path.Combine(folder.FullName, "src", "Line.elm")
        File.WriteAllText(path, "module Line exposing (..)\n\n\nit =\n    1\n")
        quickCompiler.Force() |> ignore
        Assert.Equal(Error "No such type has a line with deriving.", Docs.derived folder.FullName own [ "Line" ])
    finally
        folder.Delete true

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
