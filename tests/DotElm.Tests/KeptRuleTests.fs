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

let private reportOf text = Proofs.run [ source "Lines" (lines + text) ]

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

/// Of one for any type nothing is known yet, and that is never called a proof.
[<Theory>]
[<InlineData("all items = together items")>]
[<InlineData("all items = Ok [ { name = \"\", count = 0 } ]")>]
let ``a function for any type is no proof for its items`` (body: string) =
    let report =
        reportOf (
            together
            + """all : List (Result String Line) -> Result String (List Line)
"""
            + body
            + "\n"
        )
    Assert.True(isNotProved "all" report, Checks.text report)

/// What a decoder for a type with a rule gives is not known to keep it. That is no fault of the prover (Q003).
[<Fact>]
let ``a decoder of a type with a rule is not proved to keep it`` () =
    let report =
        reportOf
            """lineDecoder : Decode.Decoder Line
lineDecoder =
    Decode.map (\count -> { name = "", count = max 1 count }) Decode.int

read : String -> Result Decode.Error Line
read text =
    Decode.decodeString lineDecoder text
"""
    let answer = answersFor "read" report |> List.exactlyOne
    Assert.True(answer.Verdict = Checks.Verdict.Unknown, Checks.text report)
    Assert.Equal("Q004", answer.Diagnostic.Code)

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
    let report = Proofs.run [ meterSource name signature body ]
    if isKept then
        Assert.True(isProved name report, Checks.text report)
    else
        Assert.True(isNotProved name report, Checks.text report)
