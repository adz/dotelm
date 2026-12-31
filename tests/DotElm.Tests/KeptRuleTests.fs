/// Rules kept through elm/json decoders, through a function that passes items on, and through a function given as a
/// value to a library that goes over a list.
module DotElm.Tests.KeptRuleTests

open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private lines =
    """module Lines exposing (..)

import Json.Decode as Decode
import Json.Encode as Encode

type alias Line =
    invariant { count } -> count >= 1
    { name : String, count : Int }

lineFrom : String -> Int -> Result String Line
lineFrom name count =
    if count >= 1 then
        Ok { name = name, count = count }

    else
        Err ""

toJson : Line -> Encode.Value
toJson line =
    Encode.int line.count

squared : Decode.Decoder Int
squared =
    Decode.map (\number -> number * number) Decode.int
"""

let private together =
    """together : List (Result String a) -> Result String (List a)
together items =
    case items of
        [] ->
            Ok []

        first :: rest ->
            case first of
                Err problem ->
                    Err problem

                Ok one ->
                    case together rest of
                        Err problem ->
                            Err problem

                        Ok many ->
                            Ok (one :: many)
"""

type private Here = class end
let private programs = Together.Programs typeof<Here>

let private reportOf text = programs.Run(lines + text)

/// A module whose type has cases, with the constructor hidden by the invariant, and the one named function exposed.
let private meterSource name (signature: string) (body: string) =
    source
        "Lines"
        ("module Lines exposing (Meter, metreFrom, toMetre, "
         + name
         + ")\n\n"
         + """import Json.Decode as Decode
import Json.Encode as Encode

type Meter =
    invariant (Meter value) -> value >= 0
    | Meter Int

metreFrom : Int -> Result String Meter
metreFrom value =
    if value >= 0 then
        Ok (Meter value)

    else
        Err ""

toMetre : Meter -> Encode.Value
toMetre metre =
    case metre of
        Meter value ->
            Encode.int value

together : List (Result String a) -> Result String (List a)
together items =
    case items of
        [] ->
            Ok []

        first :: rest ->
            case first of
                Err problem ->
                    Err problem

                Ok one ->
                    case together rest of
                        Err problem ->
                            Err problem

                        Ok many ->
                            Ok (one :: many)

"""
         + signature
         + "\n"
         + body
         + "\n")

let private answersFor name (report: Checks.Report) =
    report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith(name + "/"))

let private isProved name (report: Checks.Report) =
    let found = answersFor name report
    Assert.True(not (List.isEmpty found), "no rule for " + name + "\n" + Checks.text report)
    found |> List.forall (fun answer -> answer.Verdict = Checks.Verdict.Proved)

/// Refused, or at least never a proof: the review's wrong programs may be caught in either way.
let private isNotProved name (report: Checks.Report) =
    answersFor name report |> List.forall (fun answer -> answer.Verdict <> Checks.Verdict.Proved)

/// A decoder that only reads a number, which cannot fault, keeps the rule through the call.
[<Theory>]
[<InlineData("read : String -> Result String Line",
             """read text =
    case Decode.decodeString Decode.int text of
        Err _ -> Err ""
        Ok count -> lineFrom "" count""",
             "read",
             true)>]
[<InlineData("read : String -> Result String Line",
             """read text =
    case Decode.decodeString (Decode.field "n" Decode.int) text of
        Err _ -> Err ""
        Ok count -> lineFrom "" count""",
             "read",
             true)>]
[<InlineData("readValue : Decode.Value -> Result String Line",
             """readValue value =
    case Decode.decodeValue Decode.int value of
        Err _ -> Err ""
        Ok count -> lineFrom "" count""",
             "readValue",
             true)>]
[<InlineData("readValueBroken : Decode.Value -> Result String Line",
             """readValueBroken value =
    case Decode.decodeValue Decode.int value of
        Err _ -> Err ""
        Ok count -> Ok { name = "", count = count }""",
             "readValueBroken",
             false)>]
[<InlineData("readBroken : String -> Result String Line",
             """readBroken text =
    case Decode.decodeString Decode.int text of
        Err _ -> Err ""
        Ok count -> Ok { name = "", count = count }""",
             "readBroken",
             false)>]
[<InlineData("read : String -> Result String Line",
             """read text =
    case Decode.decodeString (Decode.field "n" Decode.int) text of
        Err _ -> Err ""
        Ok count -> Ok { name = "", count = count }""",
             "read",
             false)>]
let ``a call into elm/json keeps the rule only when the decoded value can``
    (signature: string)
    (body: string)
    (name: string)
    isKept
    =
    let report = reportOf (signature + "\n" + body + "\n")
    if isKept then
        Assert.True(isProved name report, Checks.text report)
    else
        Assert.True(isNotProved name report, Checks.text report)

/// A decoder that holds a function of the user can fault, so no rule that runs it is proved to never fault.
[<Fact>]
let ``a decoder that holds a function is not a proof of no fault`` () =
    let report =
        reportOf
            """readFaulty : String -> Result String Line
readFaulty text =
    case Decode.decodeString (Decode.map (\number -> number * number) Decode.int) text of
        Err _ -> Err ""
        Ok count -> lineFrom "" count
"""
    Assert.True(isNotProved "readFaulty" report, Checks.text report)

/// A decoder that comes as an argument may hold anything, so nothing is known of it.
[<Fact>]
let ``a decoder that comes as an argument is refused`` () =
    let report =
        reportOf
            """read : Decode.Decoder Int -> String -> Result String Line
read decoder text =
    case Decode.decodeString decoder text of
        Err _ -> Err ""
        Ok count -> lineFrom "" count
"""
    Assert.True(isNotProved "read" report, Checks.text report)

/// A decoder that may fault stays refused however it is held or wrapped.
[<Theory>]
[<InlineData("squared")>]
[<InlineData("Decode.field \"n\" squared")>]
[<InlineData("Decode.oneOf [ squared, Decode.int ]")>]
[<InlineData("""Decode.andThen (\number -> Decode.succeed number) squared""")>]
[<InlineData("Decode.lazy (\\_ -> squared)")>]
[<InlineData("Decode.succeed Decode.int |> Decode.andThen (Decode.map2 (\\one other -> one * other) Decode.int)")>]
let ``a decoder that may fault is refused wherever it is held`` decoder =
    let text =
        """read : String -> Result String Line
read text =
    case Decode.decodeString ("""
        + decoder
        + """) text of
        Err _ -> Err ""
        Ok count -> lineFrom "" count
"""
    let report = reportOf text
    Assert.True(isNotProved "read" report, Checks.text report)

[<Fact>]
let ``a decoder that may fault is refused inside a list`` () =
    let text =
        """read : String -> Result String Line
read text =
    case Decode.decodeString (Decode.list squared) text of
        Err _ -> Err ""
        Ok counts ->
            case counts of
                count :: _ -> lineFrom "" count
                [] -> Err ""
"""
    let report = reportOf text
    Assert.True(isNotProved "read" report, Checks.text report)

[<Theory>]
[<InlineData(1, true)>]
[<InlineData(0, false)>]
let ``a decoder must keep the named rule of its payload`` count keeps =
    let report =
        reportOf (
            """lineDecoder : Decode.Decoder Line
lineDecoder =
    Decode.succeed (Line "tea" COUNT)
"""
                .Replace("COUNT", string count)
        )
    let answer = answersFor "lineDecoder" report |> List.exactlyOne
    Assert.Contains("Line.invariant1", answer.Property.Name)
    Assert.Contains("`count >= 1`", answer.Diagnostic.Found)
    Assert.Equal(keeps, answer.Verdict = Checks.Verdict.Proved && answer.Bound.IsNone)

[<Theory>]
[<InlineData("""Decode.map2 (\name count -> Line name (max 1 count)) Decode.string Decode.int""", true)>]
[<InlineData("""Decode.map2 Line Decode.string Decode.int""", false)>]
[<InlineData("""Decode.oneOf [ Decode.fail "no", Decode.lazy (\_ -> Decode.succeed (Line "tea" 1)) ]""", true)>]
[<InlineData("""Decode.oneOf [ Decode.fail "first", Decode.succeed (Line "tea" 0) ]""", false)>]
[<InlineData("""
    Decode.int |> Decode.andThen (\count ->
        if count >= 1 then Decode.succeed (Line "tea" count) else Decode.fail "count")""",
             true)>]
[<InlineData("""Decode.int |> Decode.andThen (\_ -> Decode.succeed (Line "tea" 0))""", false)>]
[<InlineData("""Decode.lazy (\_ -> Decode.oneOf [ Decode.succeed (Line "tea" 0), lineDecoder ])""", false)>]
let ``a decoder must keep the rule on every path`` expression keeps =
    let report = reportOf ("\nlineDecoder : Decode.Decoder Line\nlineDecoder =\n    " + expression + "\n")
    Assert.True((isProved "lineDecoder" report = keeps), Checks.text report)

[<Fact>]
let ``an open record cannot hide a wrong argument to a generic producer`` () =
    let report =
        reportOf
            """
decodeField : { rest | fallback : item } -> Decode.Decoder item
decodeField fields =
    Decode.succeed fields.fallback

lineDecoder : Decode.Decoder Line
lineDecoder =
    decodeField { fallback = Line "tea" 0, unused = True }
"""
    let answer = answersFor "lineDecoder" report |> List.exactlyOne
    Assert.True((answer.Verdict <> Checks.Verdict.Proved), Checks.text report)

[<Theory>]
[<InlineData("Task String Line", "Task.succeed", 1, true)>]
[<InlineData("Task Line String", "Task.fail", 1, true)>]
[<InlineData("Task Line Line", "Task.succeed", 0, false)>]
[<InlineData("Task Line Line", "Task.fail", 0, false)>]
let ``the named rule follows the success and failure positions separately`` kind make count keeps =
    let text =
        lines.Replace("import Json.Encode as Encode", "import Json.Encode as Encode\nimport Task exposing (Task)")
    let definition = $"\nmade : {kind}\nmade =\n    {make} (Line \"tea\" {count})\n"
    let report = programs.Run(text + definition)
    Assert.True((isProved "made" report = keeps), Checks.text report)

[<Fact>]
let ``the generated decoder keeps the rule`` () =
    let text =
        """module Lines exposing (..)

import Json

type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }
"""
    let report = programs.Run text
    Assert.True(isProved "lineFromJson" report, Checks.text report)

let private nested orderRule holds =
    $"""module Orders exposing (..)

import Json
import Json.Decode as Decode exposing (Decoder)

type alias Line =
    deriving Json
    invariant {{ count }} -> count >= 1
    {{ name : String, count : Int }}

type alias Order =
    deriving Json
{orderRule}    {{ id : Int, held : {holds}, note : Maybe String }}
"""

/// The value of one type with a rule goes into another through its own reader, which keeps the rule.
[<Theory>]
[<InlineData("    invariant { id } -> id >= 1\n", "Line")>]
[<InlineData("    invariant { id } -> id >= 1\n", "Maybe Line")>]
[<InlineData("    invariant { id } -> id >= 1\n", "List Line")>]
[<InlineData("    invariant { id } -> id >= 1\n", "( Int, Line )")>]
[<InlineData("    invariant { id, held } -> id >= held.count\n", "Line")>]
[<InlineData("", "Line")>]
let ``the generated decoder keeps the rules of a type inside`` (orderRule: string) (holds: string) =
    let report = programs.Run(nested orderRule holds)
    Assert.True(isProved "lineFromJson" report, Checks.text report)
    Assert.True(isProved "orderFromJson" report, Checks.text report)
    Assert.DoesNotContain(report.Answers, fun answer -> answer.Verdict = Checks.Verdict.Refused)

/// A reader that gives what breaks the rule of a type inside is refused, wherever in the pipe it stands.
[<Theory>]
[<InlineData("""Decode.succeed orderFrom
        |> Json.and Decode.int
        |> Json.and (Decode.succeed { name = "", count = 0 })
        |> Json.and (Decode.succeed Nothing)
        |> Json.checked""")>]
[<InlineData("""Decode.succeed (\id held note -> orderFrom id { held | count = 0 } note)
        |> Json.and Decode.int
        |> Json.and lineFromJson
        |> Json.and (Decode.succeed Nothing)
        |> Json.checked""")>]
[<InlineData("""Decode.succeed (\id held note -> Ok { id = id, held = held, note = note })
        |> Json.and Decode.int
        |> Json.and lineFromJson
        |> Json.and (Decode.succeed Nothing)
        |> Json.checked""")>]
[<InlineData("""Decode.map3 orderFrom Decode.int
        (Decode.map (\count -> { name = "", count = count }) Decode.int)
        (Decode.succeed Nothing)
        |> Json.checked""")>]
let ``a decoder that breaks a rule of a type inside is refused`` (body: string) =
    let text =
        nested "    invariant { id } -> id >= 1\n" "Line" + "\nwrong : Decoder Order\nwrong =\n    " + body + "\n"
    let report = programs.Run text
    let refused = answersFor "wrong" report |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Refused)
    Assert.True(not (List.isEmpty refused), Checks.text report)

/// Only a decoder of the right type gives the value, so the rule is asked of the decoder. That one may not fault.
[<Theory>]
[<InlineData("Decode.map (\\count -> { name = \"\", count = max 1 count }) Decode.int", true)>]
[<InlineData("Decode.map (\\count -> { name = \"\", count = max 0 count }) Decode.int", false)>]
[<InlineData("Decode.map (\\count -> { name = \"\", count = max 1 (count * 2) }) Decode.int", false)>]
let ``what a decoder of a type with a rule gives keeps it`` (decoder: string) isKept =
    let report =
        reportOf
            $"""lineDecoder : Decode.Decoder Line
lineDecoder =
    {decoder}

read : String -> Result Decode.Error Line
read text =
    Decode.decodeString lineDecoder text
"""
    let answer = answersFor "read" report |> List.exactlyOne
    Assert.True((isKept = (answer.Verdict = Checks.Verdict.Proved)), Checks.text report)

/// elm/json writes `type Value = Value`. There is more than one such value all the same.
[<Fact>]
let ``two values of a type that .NET makes need not be equal`` () =
    let report =
        reportOf
            """areSame : Decode.Value -> Decode.Value -> Bool
areSame first second =
    ensures result
    first == second
"""
    Assert.True(isNotProved "areSame" report, Checks.text report)

/// A wrong item among right ones is still caught.
[<Fact>]
let ``a wrong item among right ones is caught`` () =
    let all =
        """all : List (Result String Line) -> Result String (List Line)
all items =
    together (Ok { name = "", count = 0 } :: items)
"""
    let report = reportOf (together + all)
    Assert.True(isNotProved "all" report, Checks.text report)

/// A wrong item given as another argument is still caught.
[<Fact>]
let ``a wrong item as another argument is caught`` () =
    let report =
        reportOf
            """orElse : a -> List a -> a
orElse fallback items =
    case items of
        first :: _ -> first
        [] -> fallback

all : List Line -> Line
all items =
    orElse { name = "", count = 0 } items
"""
    Assert.True(isNotProved "all" report, Checks.text report)

/// Items made by a function are checked for what that function makes.
[<Theory>]
[<InlineData("build (\\_ -> { name = \"\", count = 0 }) count")>]
[<InlineData("build (\\number -> { name = \"\", count = number }) count")>]
let ``items made by a function are checked`` (made: string) =
    let text =
        """build : (Int -> a) -> Int -> List a
build make count =
    [ make count ]

all : Int -> List Line
all count =
    MADE
"""
            .Replace("MADE", made)
    let report = reportOf text
    Assert.True(isNotProved "all" report, Checks.text report)

/// A function that changes the items is checked for what it makes.
[<Fact>]
let ``a function that changes the items is checked`` () =
    let report =
        reportOf
            """twice : (a -> a) -> List a -> List a
twice change items =
    List.map change items

all : List Line -> List Line
all items =
    twice (\line -> { line | count = 0 }) items
"""
    Assert.True(isNotProved "all" report, Checks.text report)

/// The variable of a generic function stands for the ruled type, and a Line made of its parts is checked.
[<Fact>]
let ``a line made of the parts is checked`` () =
    let report =
        reportOf
            """pairs : List a -> List ( a, Int )
pairs items =
    List.map (\item -> ( item, 0 )) items

all : List Line -> List Line
all items =
    List.map (\( line, count ) -> { line | count = count }) (pairs items)
"""
    Assert.True(isNotProved "all" report, Checks.text report)

/// A signature with a rule that the function itself breaks does not help a caller that believes it.
[<Fact>]
let ``a broken rule does not help its caller`` () =
    let report =
        reportOf
            """make : Int -> Line
make count =
    { name = "", count = count }

use : Int -> Line
use count =
    make count
"""
    Assert.True(isNotProved "make" report, Checks.text report)
    Assert.True(isNotProved "use" report, Checks.text report)

/// A function whose argument has a rule, given on as a value to a library that goes over a list.
[<Theory>]
[<InlineData("encodeAll : List Line -> Encode.Value", "encodeAll items = Encode.list toJson items", "encodeAll", true)>]
[<InlineData("encodeAll : List Line -> Encode.Value",
             "encodeAll items = (List.map toJson >> Encode.list identity) items",
             "encodeAll",
             true)>]
[<InlineData("encodeAll : List Line -> Encode.Value",
             "encodeAll items = Encode.list toJson (List.map (\\line -> { line | count = 0 }) items)",
             "encodeAll",
             false)>]
let ``a function given on as a value keeps the rule of its argument``
    (signature: string)
    (body: string)
    (name: string)
    isKept
    =
    let report = reportOf (signature + "\n" + body + "\n")
    if isKept then
        Assert.True(isProved name report, Checks.text report)
    else
        Assert.True(isNotProved name report, Checks.text report)

/// Items from an argument without the name of the type have no rule, so the function's own is still asked.
[<Fact>]
let ``items without the name of the type keep no rule`` () =
    let report =
        reportOf
            """encodeAll : List { name : String, count : Int } -> Encode.Value
encodeAll items =
    Encode.list toJson items
"""
    Assert.True(isNotProved "encodeAll" report, Checks.text report)

/// A function kept in a record and called later with a wrong value is still caught.
[<Fact>]
let ``a function kept in a record is checked when called`` () =
    let report =
        reportOf
            """holder : { encode : Line -> Encode.Value }
holder =
    { encode = toJson }

encodeOne : Line -> Encode.Value
encodeOne line =
    holder.encode { line | count = 0 }
"""
    Assert.True(isNotProved "encodeOne" report, Checks.text report)

/// A function kept in a list and called later with a wrong value is still caught.
[<Fact>]
let ``a function kept in a list is checked when called`` () =
    let report =
        reportOf
            """encoders : List (Line -> Encode.Value)
encoders =
    [ toJson ]

encodeOne : Line -> Encode.Value
encodeOne line =
    case encoders of
        encode :: _ -> encode { line | count = 0 }
        [] -> Encode.null
"""
    Assert.True(isNotProved "encodeOne" report, Checks.text report)

/// The same three kinds for a rule on a type with cases.
[<Theory>]
[<InlineData("readMeter : String -> Result String Meter",
             """readMeter text =
    case Decode.decodeString Decode.int text of
        Err _ -> Err ""
        Ok value -> metreFrom value""",
             "readMeter",
             true)>]
[<InlineData("readMeter : String -> Result String Meter",
             """readMeter text =
    case Decode.decodeString Decode.int text of
        Err _ -> Err ""
        Ok value -> Ok (Meter value)""",
             "readMeter",
             false)>]
[<InlineData("allMeters : List (Result String Meter) -> Result String (List Meter)",
             "allMeters items = together items",
             "allMeters",
             false)>]
[<InlineData("allMeters : List (Result String Meter) -> Result String (List Meter)",
             "allMeters items = Ok [ Meter (-1) ]",
             "allMeters",
             false)>]
[<InlineData("encodeMeters : List Meter -> Encode.Value",
             "encodeMeters items = Encode.list toMetre (List.map (\\_ -> Meter (-1)) items)",
             "encodeMeters",
             false)>]
let ``a rule on a type with cases is kept the same way`` (signature: string) (body: string) (name: string) isKept =
    let report = programs.Run (meterSource name signature body).Text
    if isKept then
        Assert.True(isProved name report, Checks.text report)
    else
        Assert.True(isNotProved name report, Checks.text report)

[<Theory>]
[<InlineData("check")>]
[<InlineData("prove")>]
[<InlineData("build")>]
let ``an unchecked decoder rule blocks the command even with a release exception`` command =
    let folder = System.IO.Directory.CreateTempSubdirectory "dotelm-kept-"
    let write name (text: string) = System.IO.File.WriteAllText(System.IO.Path.Combine(folder.FullName, name), text)
    let decoder =
        """
lineDecoder : Decode.Decoder Line
lineDecoder =
    Decode.succeed (Line "tea" 0)
"""
    let exceptionFile =
        """[
    { "property": "Lines.lineDecoder/Line.invariant1 of result, type argument 1", "reason": "reviewed" }
]"""
    try
        System.IO.Directory.CreateDirectory(System.IO.Path.Combine(folder.FullName, "src")) |> ignore
        write "src/Lines.elm" (lines + decoder)
        write "release-exceptions.json" exceptionFile
        let options =
            match command with
            | "check" -> [ "--alone" ]
            | "build" -> [ "--release"; "--out"; System.IO.Path.Combine(folder.FullName, "Lines.dll") ]
            | _ -> []
        let code, output, errors = VerificationTests.invoke ([ command; "--project"; folder.FullName ] @ options)
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("lineDecoder", output + errors)
        Assert.Contains("error Q002", output + errors)
    finally
        folder.Delete true

[<Fact>]
let ``named result diagnostics show the written rule and the task outcome`` () =
    let fixture = System.IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "kept", "Reading.elm")
    let report = Proofs.run [ source "Reading" (System.IO.File.ReadAllText fixture) ]
    let diagnostic name code =
        let answer = answersFor name report |> List.exactlyOne
        Assert.Equal(code, answer.Diagnostic.Code)
        Assert.Contains("`count >= 1`", answer.Diagnostic.Found)
        Assert.DoesNotContain("type argument", answer.Diagnostic.Found)
        Assert.DoesNotContain("leaf", answer.Diagnostic.Found)
        Assert.DoesNotContain("arbitrary-function model", answer.Diagnostic.Found)
        answer.Diagnostic.Found
    Assert.Contains("wrongThen", diagnostic "wrongThen" "Q002")
    Assert.Contains("line = { count = 0, name = \"\" }", diagnostic "wrongThen" "Q002")
    Assert.Contains("nothing shows that wrongPipe", diagnostic "wrongPipe" "Q006")
    Assert.Contains("as its error", diagnostic "wrongError" "Q002")
    Assert.Contains("as its result", diagnostic "wrongArgument" "Q002")
    Assert.DoesNotContain(" with ", diagnostic "wrongError" "Q002")
    for name in [ "rightList"; "rightField"; "rightChecked"; "rightThen"; "lineFromJson" ] do
        Assert.True(isProved name report, Checks.text report)
    for name in
        [
            "wrongUpdate"
            "wrongThen"
            "wrongThroughPlain"
            "wrongThroughUnsigned"
            "wrongList"
            "wrongMaybe"
            "wrongOrElse"
            "wrongError"
            "wrongFlag"
            "wrongLet"
            "wrongLazy"
            "wrongPipe"
            "wrongBox"
            "wrongArgument"
            "wrongPair"
        ] do
        let answers = answersFor name report
        Assert.NotEmpty answers
        Assert.All(answers, fun answer -> Assert.NotEqual(Checks.Verdict.Proved, answer.Verdict))
    Assert.Empty(answersFor "wrongPlain" report)

/// The definitions of the fixture say by their names what is to be found.
/// What is said of the modules in these files. In the first one a name says whether it has to be proved or refused.
let private judged (files: string list) =
    let texts =
        files
        |> List.map (fun name ->
            name,
            System.IO.File.ReadAllText(System.IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "kept", name + ".elm")))
    let report = Proofs.run (texts |> List.map (fun (name, text) -> source name text))
    let named (start: string) =
        (snd texts[0]).Split '\n'
        |> Seq.filter (fun line -> line.StartsWith start && line.EndsWith " =")
        |> Seq.map (fun line -> (line.Split ' ')[0])
        |> List.ofSeq
    // Without an answer nothing holds a wrong program back.
    let isHeldBack name = answersFor name report |> List.exists (fun answer -> answer.Verdict <> Checks.Verdict.Proved)
    let problems =
        (named "right" |> List.filter (fun name -> not (isProved name report)))
        @ (named "wrong" |> List.filter (isHeldBack >> not))
    Assert.True(List.isEmpty problems, String.concat ", " problems + "\n" + Checks.text report)
    report, List.length (named "right"), List.length (named "wrong")

let private isRefused (answer: Checks.Answer) =
    answer.Verdict = Checks.Verdict.Refused || answer.Verdict = Checks.Verdict.Refuted

[<Fact>]
let ``a function that is handed to a decoder gets only what the other arguments give`` () =
    let report, right, wrong = judged [ "Handed" ]
    Assert.Equal((12, 21), (right, wrong))
    // The rule is broken for the function and for the finished order, by one mistake.
    let told =
        answersFor "wrongTask" report |> List.filter isRefused |> List.map (fun answer -> answer.Diagnostic.Found)
    Assert.Equal<string list>(List.distinct told, told)

/// Every way that elm/json and the library Json give to make a reader, to read with it and to write.
[<Fact>]
let ``no reader or writer beside the derived ones gets around a rule`` () =
    let _, right, wrong = judged [ "Derived" ]
    Assert.Equal((7, 59), (right, wrong))

/// A type can hold functions, and those need the rule of what they are given.
[<Fact>]
let ``what a type carries has to be given what it needs`` () =
    let _, right, wrong = judged [ "Carried"; "Carriers" ]
    Assert.Equal((12, 37), (right, wrong))

/// The rule is asked wherever a value goes into the codec, also in another module.
[<Fact>]
let ``a codec that several definitions share is asked for the rule where it is used`` () =
    let report, right, wrong = judged [ "Shares"; "Shared"; "Carriers" ]
    Assert.Equal((20, 49), (right, wrong))
    // Nothing is said against the codec itself.
    for name in [ "lineCodec"; "lineWriter"; "setup" ] do
        Assert.True(isProved name report, name)
    for name in [ "lostWithoutSignature"; "lostToArgument"; "lostInType"; "lostInList"; "lostInMap2"; "lostHidden" ] do
        let isOpen (answer: Checks.Answer) = answer.Verdict <> Checks.Verdict.Proved
        Assert.True(answersFor name report |> List.exists isOpen, name)

/// For a list of any length: with the rule in the signature, and through a function for every type.
[<Fact>]
let ``a function that calls itself keeps the rule of the items`` () =
    let _, right, wrong = judged [ "Together" ]
    Assert.Equal((5, 13), (right, wrong))

/// What comes out of a Dict was put in: read, changed and written, with any number of values.
[<Fact>]
let ``a Dict of a type with a rule is read and written`` () =
    let report, right, wrong = judged [ "Keyed" ]
    Assert.Equal((9, 29), (right, wrong))
    // What is not wrong is proved, and so is all that is derived.
    let isOpen (answer: Checks.Answer) =
        answer.Verdict <> Checks.Verdict.Proved && not (answer.Property.Name.StartsWith "wrong")
    Assert.Empty(report.Answers |> List.filter isOpen |> List.map (fun answer -> answer.Property.Name))

/// The rule is somewhere inside data of any depth: read, changed and written.
[<Fact>]
let ``a type that contains itself keeps the rules inside`` () =
    let report, right, wrong = judged [ "Deep" ]
    Assert.Equal((10, 13), (right, wrong))
    // What is not wrong is proved, and so is all that is derived.
    let isOpen (answer: Checks.Answer) =
        let name = answer.Property.Name
        answer.Verdict <> Checks.Verdict.Proved && not (name.StartsWith "wrong" || name.StartsWith "broken/")
    Assert.Empty(report.Answers |> List.filter isOpen |> List.map (fun answer -> answer.Property.Name))

/// Nothing is known of a text, but what the reader gives keeps the rule on its way through other functions.
[<Fact>]
let ``what comes out of a derived reader keeps its rule until it is changed`` () =
    let _, right, wrong = judged [ "Received" ]
    Assert.Equal((37, 61), (right, wrong))

/// The code tests what the rule says, so nobody has to know what `String.trim` or `List.sort` does.
[<Fact>]
let ``a rule is proved by the same test on the way there`` () =
    let _, right, wrong = judged [ "Tested" ]
    Assert.Equal((9, 18), (right, wrong))

/// Nothing is asked where a program is started, so its functions are asked about any flags.
[<Fact>]
let ``the flags of a program keep no rule`` () =
    let report, right, wrong = judged [ "Flags" ]
    Assert.Equal((4, 21), (right, wrong))
    // Where no type with a rule is near the flags there is nothing to ask.
    Assert.Empty([ "plainTested"; "plainInPlace"; "plainStart" ] |> List.collect (fun name -> answersFor name report))
    for name in [ "wrongPlain"; "wrongLambda"; "wrongNamed"; "wrongHeld" ] do
        let hints =
            answersFor name report
            |> List.filter (fun answer -> answer.Verdict <> Checks.Verdict.Proved)
            |> List.map (fun answer -> answer.Diagnostic.Hint)
        Assert.All(hints, (fun hint -> Assert.StartsWith("The flags come from outside", hint)))

/// The model and the messages are asked for a rule where they are made, or else where they are used.
[<Fact>]
let ``what a program holds keeps the rules that its signature names`` () =
    let report, right, wrong = judged [ "Programs" ]
    Assert.Equal((6, 12), (right, wrong))
    for name in [ "wrongPlainModel"; "wrongUnsignedModel"; "wrongNewsUnsigned" ] do
        let hints =
            answersFor name report
            |> List.filter (fun answer -> answer.Verdict <> Checks.Verdict.Proved)
            |> List.map (fun answer -> answer.Diagnostic.Hint)
        Assert.All(hints, (fun hint -> Assert.Contains("the signature of the program", hint)))

let private moreAppCases =
    """
wrongLoad : Cmd Msg
wrongLoad =
    rightLoad (Task.succeed { name = "", count = 0 })

wrongUnused =
    let
        discarded =
            rightCount (Decode.succeed { name = "", count = 0 })
    in
    0

unspecifiedCount =
    rightCount

wrongLambda : Task Never (List Int) -> Cmd Msg
wrongLambda task =
    Task.perform (\items -> Added { name = "", count = List.length items }) task

rightForward : Bool -> Decoder Line -> Int
rightForward use =
    if use then
        \decoder -> rightCount decoder

    else
        \_ -> 0

rightGuarded : Int -> Int
rightGuarded count =
    if count >= 1 then
        rightCount (Decode.succeed { name = "", count = count })

    else
        0

wrongGuarded : Int -> Int
wrongGuarded count =
    if count < 1 then
        rightCount (Decode.succeed { name = "", count = count })

    else
        0

wrongSibling : ( Decoder Line, Decoder Line )
wrongSibling =
    ( Decode.succeed { name = "", count = 1 }, Decode.succeed { name = "", count = 0 } )
"""

[<Fact>]
let ``result callbacks and opaque arguments keep their named rules`` () =
    let fixture = System.IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "kept", "App.elm")
    let report = Proofs.run [ source "App" (System.IO.File.ReadAllText fixture + moreAppCases) ]
    let hasVerdict verdict name =
        match answersFor name report with
        | [] -> false
        | answers -> List.forall (fun (answer: Checks.Answer) -> answer.Verdict = verdict) answers
    let kept = hasVerdict Checks.Verdict.Proved
    let refused = hasVerdict Checks.Verdict.Refused
    let problems =
        [
            "rightLoad", kept "rightLoad"
            "rightAttempt", kept "rightAttempt"
            "rightPipe", kept "rightPipe"
            "rightInUpdate", kept "rightInUpdate"
            "rightHelper", kept "rightHelper"
            "rightCount", List.isEmpty (answersFor "rightCount" report)
            "rightForward", kept "rightForward"
            "rightGuarded", kept "rightGuarded"
            "wrongLoad", refused "wrongLoad"
            "wrongUnused", refused "wrongUnused"
            "wrongGuarded", refused "wrongGuarded"
            "wrongSibling",
            (match answersFor "wrongSibling" report with
             | [ answer ] -> answer.Verdict = Checks.Verdict.Refused && answer.Diagnostic.Code = "Q002"
             | _ -> false)
            "unspecifiedCount",
            answersFor "unspecifiedCount" report
            |> List.exists (fun answer ->
                answer.Verdict = Checks.Verdict.Unknown
                && answer.Diagnostic.Code = "Q006"
                && answer.Diagnostic.Range.Start.Line = 101)
            "wrongLambda",
            answersFor "wrongLambda" report
            |> List.exists (fun answer ->
                answer.Verdict = Checks.Verdict.Refused
                && answer.Diagnostic.Found.Contains("the check can only cover small inputs here")
                && answer.Diagnostic.Hint.Contains("a name and a signature"))
            "wrongAttempt", refused "wrongAttempt"
            "wrongCmd", refused "wrongCmd"
            "wrongUse", refused "wrongUse"
            "wrongCount", not (List.isEmpty (answersFor "wrongCount" report)) && isNotProved "wrongCount" report
            "message wording",
            answersFor "wrongCmd" report
            |> List.exists (fun answer ->
                answer.Diagnostic.Found.Contains("wrongCmd can make a Msg that breaks a rule of what it holds")
                && answer.Diagnostic.Found.Contains("`count >= 1`"))
            "related refusals",
            report.Answers
            |> List.forall (fun answer -> not (answer.Diagnostic.Found.Contains("another rule of this definition")))
        ]
        |> List.choose (fun (name, matches) -> if matches then None else Some name)
    Assert.True(List.isEmpty problems, String.concat ", " problems + "\n" + Checks.text report)

[<Theory>]
[<InlineData("( Decode.Decoder Line, Int )", "( Decode.succeed (Line \"\" COUNT), 1 )")>]
[<InlineData("{ decoder : Decode.Decoder Line }", "{ decoder = Decode.succeed (Line \"\" COUNT) }")>]
[<InlineData("List (Decode.Decoder Line)", "[ Decode.succeed (Line \"\" COUNT) ]")>]
[<InlineData("Maybe (Decode.Decoder Line)", "Just (Decode.succeed (Line \"\" COUNT))")>]
[<InlineData("Box (Decode.Decoder Line)", "Box (Decode.succeed (Line \"\" COUNT))")>]
[<InlineData("{ make : () -> Decode.Decoder Line }", "{ make = \\_ -> Decode.succeed (Line \"\" COUNT) }")>]
let ``a decoder inside another value has its rule checked`` (kind: string) (body: string) =
    let wrapper =
        """
type Box item
    = Box item

made : KIND
made =
    BODY
"""
    let report count = reportOf (wrapper.Replace("KIND", kind).Replace("BODY", body.Replace("COUNT", count)))
    let right = report "1"
    let wrong = report "0"
    Assert.True(isProved "made" right, Checks.text right)
    let refused = answersFor "made" wrong |> List.exactlyOne
    Assert.Equal(Checks.Verdict.Refused, refused.Verdict)
    Assert.Contains("`count >= 1`", refused.Diagnostic.Found)

[<Fact>]
let ``a decoder cannot supply a callback with a rule it was not asked to keep`` () =
    let report =
        reportOf
            """
fix : Line -> Line
fix line =
    { line | name = "fixed" }

plainDecoder : Decode.Decoder { name : String, count : Int }
plainDecoder =
    Decode.succeed { name = "", count = 0 }

made : Decode.Decoder Line
made =
    Decode.map fix plainDecoder
"""
    Assert.Contains(
        report.Answers,
        fun answer -> answer.Property.Name.StartsWith("made/") && answer.Verdict = Checks.Verdict.Refused
    )

[<Fact>]
let ``an opaque argument rule is not silently assumed`` () =
    let report =
        reportOf
            """
use : Decode.Decoder Line -> Int
use decoder =
    0

call : Int
call =
    use (Decode.succeed (Line "" 0))
"""
    Assert.Empty(answersFor "use" report)
    let refused = answersFor "call" report |> List.exactlyOne
    Assert.Equal(Checks.Verdict.Refused, refused.Verdict)
    Assert.Equal("Q002", refused.Diagnostic.Code)
    Assert.Contains("`count >= 1`", refused.Diagnostic.Found)

[<Theory>]
[<InlineData("Wrapped", "Wrapped (Decode.succeed (Line \"\" 0))")>]
[<InlineData("Generic Int", "Generic 7 (Decode.succeed (Line \"\" 0))")>]
[<InlineData("Recursive", "Later (Decode.succeed (Now (Line \"\" 0)))")>]
let ``a named decoder in the case of a custom type is not silently left out`` (kind: string) (body: string) =
    let wrapper =
        """
type Wrapped
    = Wrapped (Decode.Decoder Line)


type Generic item
    = Generic item (Decode.Decoder Line)


type Recursive
    = Later (Decode.Decoder Recursive)
    | Now Line

made : KIND
made =
    BODY
"""
    let report = reportOf (wrapper.Replace("KIND", kind).Replace("BODY", body))
    let refused = answersFor "made" report |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Refused)
    Assert.NotEmpty refused
    Assert.Contains("`count >= 1`", (List.head refused).Diagnostic.Found)
