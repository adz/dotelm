/// Elm's own packages beside elm/core as compiled programs use them. What is expected comes
/// from their documentation, and from their JavaScript where that says more.
module DotElm.Tests.PackageTests

open System
open System.Collections.Generic
open System.IO
open System.Net
open System.Net.Http
open System.Text
open System.Threading
open System.Threading.Tasks
open DotElm
open DotElm.Core
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests
open DotElm.Tests.Libraries
open DotElm.Tests.Things
open Xunit

let private library =
    lazy
        (let folder = Directory.CreateTempSubdirectory("dotelm-package-").FullName
         Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
         File.WriteAllText(
             Path.Combine(folder, "elm.json"),
             """{ "type": "package", "name": "demo/things", "version": "1.0.0", "exposed-modules": [ "Things" ], "elm-version": "0.19.0 <= v < 0.20.0", "dependencies": { "elm/core": "1.0.0 <= v < 2.0.0" } }"""
         )
         File.WriteAllText(
             Path.Combine(folder, "src/Things.elm"),
             "foreign module Things exposing (note)\n\nimport Task exposing (Task)\n\nnote : String -> Task x ()\n"
         )
         AppDomain.CurrentDomain.ProcessExit.Add(fun _ ->
             try
                 Directory.Delete(folder, true)
             with _ ->
                 ())
         Libraries.withLibraries [ folder ] [ typeof<Meter>.Assembly ])

let private header =
    """module Main exposing (..)
import Array
import Bytes exposing (Bytes, Endianness(..))
import Bytes.Decode as BD
import Bytes.Encode as BE
import Dict exposing (Dict)
import File exposing (File)
import File.Download
import File.Select
import Html exposing (Html)
import Html.Attributes as HA
import Html.Events as HV
import Html.Keyed
import Html.Lazy
import Http
import Json.Decode as D
import Json.Encode as E
import Parser exposing ((|.), (|=), Parser)
import Process
import Regex
import Set
import Task exposing (Task)
import Things
import Time
import Url
import Url.Builder
import Url.Parser as P exposing ((</>), (<?>))
import Url.Parser.Query as Q
"""
let private mainSource text = source "Main" (header + text)

let private make text _ _ = Generated.Running(Generated.imageWith library.Value [ mainSource text ])

/// Works out every expression in one program, and compares all of them.
let private shows definitions (wanted: (string * string) list) =
    let text =
        wanted |> List.mapi (fun index (expression, _) -> $"\nit{index} =\n    {expression}\n") |> String.concat ""
    let program = make (definitions + "\n" + text) (wanted |> List.mapi (fun index _ -> $"it{index}")) None
    program.Start()
    let wrong = [
        for index, (expression, expected) in List.indexed wanted do
            let found = program.Show("Main", $"it{index}")
            if found <> expected then $"{expression}\n   wanted {expected}\n   found  {found}"
    ]
    Assert.True(wrong.IsEmpty, String.Join("\n", wrong))

[<Fact>]
let ``Bytes are equal when they hold the same bytes, unlike in a browser`` () =
    shows "" [
        "BE.encode (BE.unsignedInt8 1) == BE.encode (BE.unsignedInt8 2)", "False"
        "BE.encode (BE.sequence []) == BE.encode (BE.unsignedInt8 1)", "False"
        "BE.encode (BE.unsignedInt8 1) == BE.encode (BE.unsignedInt8 1)", "True"
    ]

[<Fact>]
let ``janitor json array and alternative cases retain the public Elm semantics`` () =
    // pr-9/22 extend browser-only array-likes; plain JSON still distinguishes arrays from indexed objects.
    // pr-22/32 distinguish linked alternatives from map argument arrays in the private virtual-DOM equality helper.
    shows "" [
        "D.decodeString (D.list D.int) \"[1,2]\"", "Ok [1,2]"
        "D.decodeString (D.array D.int) \"[]\"", "Ok (Array.fromList [])"
        "D.decodeString (D.list D.int) \"{\\\"0\\\":1,\\\"length\\\":1}\" |> Result.toMaybe", "Nothing"
        "D.decodeString (D.oneOf [ D.fail \"first\", D.int ]) \"7\"", "Ok 7"
        "D.decodeString (D.oneOf []) \"7\" |> Result.toMaybe", "Nothing"
        "D.decodeString (D.oneOf [ D.int ]) \"true\" |> Result.toMaybe", "Nothing"
        "D.decodeString (D.map2 (+) (D.index 0 D.int) (D.index 1 D.int)) \"[2,3]\"", "Ok 5"
        "D.decodeString (D.map2 (+) (D.index 0 D.int) (D.index 1 D.int)) \"[2,true]\" |> Result.toMaybe", "Nothing"
    ]

[<Fact>]
let ``JSON is written as JavaScript writes it`` () =
    shows "" [
        "E.encode 0 (E.object [ ( \"name\", E.string \"Tom\" ), ( \"age\", E.int 42 ), ( \"name\", E.string \"Ann\" ) ])",
        "\"{\\\"name\\\":\\\"Ann\\\",\\\"age\\\":42}\""
        "E.encode 2 (E.list identity [ E.object [ ( \"a\", E.list E.int [ 1, 2 ] ), ( \"b\", E.null ) ], E.list E.int [], E.object [], E.bool True ])",
        "\"[\\n  {\\n    \\\"a\\\": [\\n      1,\\n      2\\n    ],\\n    \\\"b\\\": null\\n  },\\n  [],\\n  {},\\n  true\\n]\""
        "String.length (E.encode 99 (E.list E.int [ 1 ]))", "15"
        "E.encode -1 (E.list E.float [ 1, 1.5, 1.0e21, 0 / 0, 1 / 0, -0.0, 1.0e-7 ])",
        "\"[1,1.5,1e+21,null,null,0,1e-7]\""
        "E.encode 0 (E.int 9223372036854775807)", "\"9223372036854775807\""
        "E.encode 0 (E.string \"\\u{0001}\\t\\n\\\"\\\\/é\\u{1F600}\\u{2028}\") == \"\\\"\\\\u0001\\\\t\\\\n\\\\\\\"\\\\\\\\/é\\u{1F600}\\u{2028}\\\"\"",
        "True"
        "E.encode 0 (E.set E.int (Set.fromList [ 3, 1, 3 ])) ++ E.encode 0 (E.array E.int (Array.fromList [ 3, 1 ]))",
        "\"[1,3][3,1]\""
        "E.encode 0 (E.dict String.fromInt E.bool (Dict.fromList [ ( 2, True ), ( 1, False ) ]))",
        "\"{\\\"1\\\":false,\\\"2\\\":true}\""
        "E.int 1 == E.float 1", "True"
        "[ E.float 1.5 == E.int 1, E.int 1 == E.float 1.5, E.float 1.0e300 == E.int 9223372036854775807, E.float 1.0e18 == E.int 1000000000000000000 ]",
        "[False,False,False,True]"
        "E.object [ ( \"a\", E.int 1 ), ( \"b\", E.int 2 ) ] == E.object [ ( \"b\", E.int 2 ), ( \"a\", E.int 1 ) ]",
        "True"
        "E.list E.int [ 1, 2 ] == E.list E.int [ 2, 1 ]", "False"
        "E.object [ ( \"a\", E.int 1 ) ] == E.object [ ( \"a\", E.int 1 ), ( \"b\", E.int 2 ) ]", "False"
    ]

[<Fact>]
let ``JSON made by a library keeps the last of two equal fields`` () =
    Assert.Equal(
        "{\"b\":3,\"a\":1}",
        string (
            Json.Object [ KeyValuePair("b", Json.Of 2L); KeyValuePair("a", Json.Of 1L); KeyValuePair("b", Json.Of 3L) ]
        )
    )

[<Fact>]
let ``JSON is decoded, or the problem is named`` () =
    let definitions =
        """
type alias Eight = { a : Int, b : Int, c : Int, d : Int, e : Int, f : Int, g : Int, h : Int }

at : Int -> D.Decoder Int
at n = D.index n D.int

type Tree = Tree Int (List Tree)

tree : D.Decoder Tree
tree = D.map2 Tree (D.field "n" D.int) (D.field "in" (D.list (D.lazy (\_ -> tree))))

size (Tree n inner) = n + List.sum (List.map size inner)

nested : Int -> Int
nested depth =
    case D.decodeString tree (String.repeat depth "{\"n\":1,\"in\":[" ++ "{\"n\":1,\"in\":[]}" ++ String.repeat depth "]}") of
        Ok found -> deep 0 [ found ]
        Err _ -> -1

deep : Int -> List Tree -> Int
deep total trees =
    case trees of
        [] -> total
        (Tree n inner) :: rest -> deep (total + n) (inner ++ rest)

problem : D.Decoder a -> String -> String
problem decoder text =
    case D.decodeString decoder text of
        Ok _ -> "no problem"
        Err error -> D.errorToString error
"""
    shows definitions [
        "D.decodeString D.int \" 42 \"", "Ok 42"
        "List.map (D.decodeString D.int) [ \"1.0\", \"1e3\", \"-0\", \"9223372036854775807\" ]",
        "[Ok 1,Ok 1000,Ok 0,Ok 9223372036854775807]"
        "List.map (problem D.int) [ \"3.14\", \"9223372036854775808\", \"true\" ] |> List.map (String.right 16)",
        "[\"Expecting an INT\",\"Expecting an INT\",\"Expecting an INT\"]"
        "D.decodeString D.float \"[1]\" |> Result.toMaybe", "Nothing"
        "D.decodeString D.float \"1e400\"", "Ok Infinity"
        "D.decodeString (D.list D.string) \"[\\\"a\\\\n\\\\u00e9\\\\ud83d\\\\ude00\\\",\\\"\\\"]\"",
        "Ok [\"a\\né😀\",\"\"]"
        "D.decodeString (D.array D.bool) \"[true,false]\"", "Ok (Array.fromList [True,False])"
        "D.decodeString (D.nullable D.int) \"null\"", "Ok Nothing"
        "D.decodeString (D.dict D.int) \"{\\\"b\\\":2,\\\"a\\\":1,\\\"b\\\":3}\"",
        "Ok (Dict.fromList [(\"a\",1),(\"b\",3)])"
        "D.decodeString (D.keyValuePairs D.int) \"{\\\"b\\\":2,\\\"a\\\":1}\"", "Ok [(\"b\",2),(\"a\",1)]"
        "D.decodeString (D.at [ \"a\", \"b\" ] D.int) \"{\\\"a\\\":{\\\"b\\\":5}}\"", "Ok 5"
        "D.decodeString (D.oneOf [ D.map String.fromInt D.int, D.string, D.null \"none\" ] |> D.list) \"[1,\\\"x\\\",null]\"",
        "Ok [\"1\",\"x\",\"none\"]"
        "D.decodeString (D.maybe (D.field \"x\" D.int)) \"{}\"", "Ok Nothing"
        "D.decodeString (D.oneOrMore (::) D.int) \"[1,2]\"", "Ok [1,2]"
        "problem (D.oneOrMore (::) D.int) \"[]\" |> String.right 33", "\"a ARRAY with at least ONE element\""
        "D.decodeString (D.map8 Eight (at 0) (at 1) (at 2) (at 3) (at 4) (at 5) (at 6) (at 7)) \"[1,2,3,4,5,6,7,8]\"",
        "Ok { a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8 }"
        "D.decodeString (D.map3 (\\a b c -> [ a, b, c ]) (at 2) (at 1) (at 0)) \"[1,2,3]\"", "Ok [3,2,1]"
        "D.decodeString (D.field \"v\" D.int |> D.andThen (\\v -> if v == 2 then D.field \"x\" D.string else D.fail \"old\")) \"{\\\"v\\\":2,\\\"x\\\":\\\"new\\\"}\"",
        "Ok \"new\""
        "D.decodeString D.value \"{\\\"a\\\":[1]}\" |> Result.map (E.encode 0)", "Ok \"{\\\"a\\\":[1]}\""
        "D.decodeValue (D.field \"a\" D.int) (E.object [ ( \"a\", E.int 7 ) ])", "Ok 7"
        "nested 5000", "5001"
        "problem (D.field \"a\" (D.index 1 D.int)) \"{\\\"a\\\":[1,\\\"x\\\"]}\"",
        "\"Problem with the value at json.a[1]:\\n\\n    \\\"x\\\"\\n\\nExpecting an INT\""
        "problem (D.field \"b\" D.int) \"{}\"",
        "\"Problem with the given value:\\n\\n{}\\n\\nExpecting an OBJECT with a field named `b`\""
        "problem (D.index 3 D.int) \"[]\"",
        "\"Problem with the given value:\\n\\n[]\\n\\nExpecting a LONGER array. Need index 3 but only see 0 entries\""
        "D.decodeString (D.field \"a\" (D.oneOf [ D.fail \"x\", D.map (always \"\") D.int ])) \"{\\\"a\\\":true}\" == Err (D.Field \"a\" (D.OneOf [ D.Failure \"x\" (E.bool True), D.Failure \"Expecting an INT\" (E.bool True) ]))",
        "True"
        "List.filter (\\text -> D.decodeString D.value text /= Err (D.Failure \"\" E.null) && Result.toMaybe (D.decodeString D.value text) /= Nothing) [ \"\", \"01\", \"1.\", \".5\", \"+1\", \"1e\", \"[1,]\", \"{\\\"a\\\":1,}\", \"{a:1}\", \"'a'\", \"\\\"\\n\\\"\", \"\\\"\\\\x\\\"\", \"\\\"\\\\u12g4\\\"\", \"tru\", \"nulls\", \"1 2\", \"[1\", \"{\\\"a\\\"}\", \"\\\"a\", \"NaN\", \"-\", \"//\" ]",
        "[]"
        "problem D.int \"[1,]\"",
        "\"Problem with the given value:\\n\\n\\\"[1,]\\\"\\n\\nThis is not valid JSON! Expected a value at character 4, but found ']'.\""
    ]

[<Fact>]
let ``bytes hold what was put in them`` () =
    let definitions =
        """
bytes : List BE.Encoder -> Bytes
bytes encoders = BE.encode (BE.sequence encoders)

numbers : Bytes -> Maybe (List Int)
numbers all =
    let
        step ( left, found ) = if left <= 0 then BD.succeed (BD.Done (List.reverse found)) else BD.map (\n -> BD.Loop ( left - 1, n :: found )) BD.unsignedInt8
    in
    BD.decode (BD.loop ( Bytes.width all, [] ) step) all

there : BE.Encoder -> BD.Decoder a -> Maybe a
there encoder decoder = BD.decode decoder (BE.encode encoder)
"""
    shows definitions [
        "numbers (bytes [ BE.unsignedInt8 7, BE.signedInt8 -1, BE.unsignedInt16 BE 258, BE.unsignedInt16 LE 258, BE.signedInt32 BE -2, BE.unsignedInt32 LE 16909060 ])",
        "Just [7,255,1,2,2,1,255,255,255,254,4,3,2,1]"
        "numbers (bytes [ BE.unsignedInt8 257, BE.signedInt16 BE 65537 ])", "Just [1,0,1]"
        "numbers (bytes [ BE.float32 BE 1.5, BE.float64 LE -2 ])", "Just [63,192,0,0,0,0,0,0,0,0,0,192]"
        "numbers (bytes [ BE.float32 BE (0 / 0), BE.float64 BE -(0 / 0) ])", "Just [127,192,0,0,127,248,0,0,0,0,0,0]"
        "numbers (bytes [ BE.string \"aé€😀\" ])", "Just [97,195,169,226,130,172,240,159,152,128]"
        "( BE.getStringWidth \"aé€😀\", Bytes.width (BE.encode (BE.string \"aé€😀\")) )", "(10,10)"
        "there (BE.string \"aé€😀\") (BD.string 10)", "Just \"aé€😀\""
        "there (BE.string \"aé€😀\") (BD.string 11)", "Nothing"
        "there (BE.string \"ab\") (BD.map2 Tuple.pair BD.unsignedInt8 (BD.string 9223372036854775807))", "Nothing"
        "there (BE.signedInt8 -5) BD.signedInt8", "Just -5"
        "[ there (BE.signedInt16 LE -300) (BD.signedInt16 LE), there (BE.signedInt32 LE -70000) (BD.signedInt32 LE), there (BE.unsignedInt32 BE 4294967295) (BD.unsignedInt32 BE) ]",
        "[Just -300,Just -70000,Just 4294967295]"
        "[ there (BE.float64 BE 0.1) (BD.float64 BE), there (BE.float32 LE 0.5) (BD.float32 LE) ]",
        "[Just 0.1,Just 0.5]"
        "there (BE.unsignedInt8 1) (BD.unsignedInt16 BE)", "Nothing"
        "there (BE.unsignedInt8 1) (BD.bytes -1) |> Maybe.map Bytes.width", "Nothing"
        "(there (BE.unsignedInt8 1) BD.fail |> Maybe.map (\\n -> n + 1)) == Nothing", "True"
        "there (BE.string \"hello\") (BD.bytes 3) |> Maybe.map (\\part -> ( BD.decode (BD.string 2) part, BD.decode (BD.string 4) part, numbers (BE.encode (BE.bytes part)) ))",
        "Just (Just \"he\",Nothing,Just [104,101,108])"
        "bytes [ BE.string \"ab\" ] == BE.encode (BE.string \"ab\")", "True"
        "bytes [ BE.string \"ab\" ]", "<2 bytes>"
    ]

[<Fact>]
let ``bytes decode only complete UTF-8 characters`` () =
    let definitions =
        """
read count values =
    values |> List.map BE.unsignedInt8 |> BE.sequence |> BE.encode |> BD.decode (BD.string count)
"""
    shows definitions [
        "read 2 [ 0xC0, 0 ]", "Nothing"
        "read 4 [ 0x80, 0x80, 0x80, 0x80 ]", "Nothing"
        "read 2 [ 0xC2, 65 ]", "Nothing"
        "read 2 [ 0xE2, 0x82 ]", "Nothing"
        "read 2 [ 0xE2, 0x82, 0xAC ]", "Nothing"
        "read 3 [ 0xE0, 0x9F, 0xBF ]", "Nothing"
        "read 3 [ 0xED, 0xA0, 0x80 ]", "Nothing"
        "read 4 [ 0xF4, 0x90, 0x80, 0x80 ]", "Nothing"
        "read 4 [ 0xFF, 0x80, 0x80, 0x80 ]", "Nothing"
        "read 5 [ 0, 0xF0, 0x9F, 0x98, 0x80 ] == Just \"\\u{0000}😀\"", "True"
    ]

[<Fact>]
let ``URLs are taken apart and put together`` () =
    let definitions =
        """
type Route = Blog Int | User String | Search (Maybe String) (Maybe Int)

route : P.Parser (Route -> a) a
route =
    P.oneOf
        [ P.map Blog (P.s "blog" </> P.int)
        , P.map User (P.s "user" </> P.string)
        , P.map Search (P.s "search" <?> Q.string "q" <?> Q.int "page")
        ]

find : String -> Maybe Route
find text = Url.fromString ("https://example.com" ++ text) |> Maybe.andThen (P.parse route)
"""
    shows definitions [
        "Url.fromString \"https://example.com:443/a/b?q=1#top\"",
        "Just { fragment = Just \"top\", host = \"example.com\", path = \"/a/b\", port_ = Just 443, protocol = Https, query = Just \"q=1\" }"
        "Url.fromString \"https://example.com:443/a/b?q=1#top\" |> Maybe.map Url.toString",
        "Just \"https://example.com:443/a/b?q=1#top\""
        "List.map Url.fromString [ \"example.com\", \"ftp://example.com\", \"http://\", \"http://a@b.com\" ]",
        "[Nothing,Nothing,Nothing,Nothing]"
        "Url.percentEncode \"a b/é?&=+~*'()!€😀\"", "\"a%20b%2F%C3%A9%3F%26%3D%2B~*'()!%E2%82%AC%F0%9F%98%80\""
        "List.map Url.percentDecode [ \"a%20b%2f%C3%A9+\", \"%\", \"%2\", \"%zz\", \"%C3\", \"%ff\", \"%F0%9F%98%80x\" ]",
        "[Just \"a b/é+\",Nothing,Nothing,Nothing,Nothing,Nothing,Just \"😀x\"]"
        "Url.Builder.absolute [ \"a\", \"b c\" ] [ Url.Builder.string \"q\" \"x&y\", Url.Builder.int \"n\" 3 ]",
        "\"/a/b c?q=x%26y&n=3\""
        "List.map find [ \"/blog/42\", \"/blog/x\", \"/user/sam/\", \"/search?page=2&q=a%20b\", \"/search\", \"/none\" ]",
        "[Just (Blog 42),Nothing,Just (User \"sam\"),Just (Search (Just \"a b\") (Just 2)),Just (Search Nothing Nothing),Nothing]"
    ]

let private parsers =
    """
type Sum = Number Int | Add Sum Sum | Named String

term : Parser Sum
term =
    Parser.oneOf
        [ Parser.succeed identity |. Parser.symbol "(" |= Parser.lazy (\_ -> sum) |. Parser.symbol ")"
        , Parser.map Number Parser.int
        , { start = Char.isLower, inner = Char.isAlphaNum, reserved = Set.fromList [ "let" ] }
            |> Parser.variable
            |> Parser.map Named
        ]

sum : Parser Sum
sum =
    let
        more left =
            Parser.oneOf
                [ Parser.succeed (Add left >> Parser.Loop) |. Parser.symbol "+" |. Parser.spaces |= spaced term
                , Parser.succeed (Parser.Done left)
                ]
    in
    spaced term |> Parser.andThen (\first -> Parser.loop first more)

spaced : Parser a -> Parser a
spaced parser = Parser.succeed identity |= parser |. Parser.spaces

read : String -> Result (List ( Int, Int, Parser.Problem )) Sum
read = whole sum

whole : Parser a -> String -> Result (List ( Int, Int, Parser.Problem )) a
whole parser =
    Parser.run (parser |. Parser.end) >> Result.mapError (List.map (\{ row, col, problem } -> ( row, col, problem )))

number : Parser Float
number =
    Parser.number
        { int = Just toFloat
        , hex = Just toFloat
        , octal = Just toFloat
        , binary = Just toFloat
        , float = Just identity
        }

readAll : Parser a -> String -> List (Maybe a)
readAll parser = String.split " " >> List.map (Parser.run parser >> Result.toMaybe)

until : String -> Parser ( Int, Int, Int )
until = Parser.chompUntil >> place

place : Parser () -> Parser ( Int, Int, Int )
place parser =
    Parser.succeed (\( row, column ) offset -> ( row, column, offset ))
        |. parser
        |= Parser.getPosition
        |= Parser.getOffset
"""

[<Fact>]
let ``texts are parsed, and what is wrong has its place`` () =
    shows parsers [
        "read \"1 + (x+31) + y2\"", "Ok (Add (Add (Number 1) (Add (Named \"x\") (Number 31))) (Named \"y2\"))"
        "read \"1 +\\n let\"", "Err [(2,2,ExpectingSymbol \"(\"),(2,2,ExpectingInt),(2,2,ExpectingVariable)]"
        "read \"9223372036854775807\"", "Ok (Number 9223372036854775807)"
        "readAll Parser.int \"9223372036854775808 0x8000000000000000 0x 1.5 1e3  12a\"",
        "[Nothing,Nothing,Nothing,Nothing,Nothing,Nothing,Just 12]"
        "readAll number \"0x1f 0b101 0o17 0 .5 1.5e-3 99999999999999999999.5 1e+\"",
        "[Just 31,Just 5,Just 15,Just 0,Just 0.5,Just 0.0015,Just 100000000000000000000,Nothing]"
        // Its documentation gives the place where the text starts, which its JavaScript does not do for the column.
        "Parser.run (until \"42\") \"Is 42 the answer?\"", "Ok (1,4,3)"
        "Parser.run (until \"b\") \"a\\n😀é b\"", "Ok (2,4,6)"
        "Parser.run (until \"no\") \"a\\n😀é b\" |> Result.mapError (List.map (\\{ row, col } -> ( row, col )))",
        "Err [(2,5)]"
        "whole (place (Parser.token \"😀\\nab\")) \"😀\\nab\"", "Ok (2,3,5)"
        "whole (place (Parser.chompWhile (always True))) \"é😀\\n😀\"", "Ok (2,2,6)"
        "whole (place (Parser.multiComment \"{-\" \"-}\" Parser.Nestable)) \"{- a {- b\\n -} -}\"", "Ok (2,7,16)"
        "whole (place (Parser.lineComment \"--\")) \"-- to the end\"", "Ok (1,14,13)"
        "Parser.run (Parser.getChompedString (Parser.chompUntilEndOr \"\\n\")) \"one\\ntwo\"", "Ok \"one\""
    ]

[<Fact>]
let ``regular expressions find what they do in JavaScript`` () =
    let definitions =
        """
with : Bool -> Bool -> String -> Regex.Regex
with caseInsensitive multiline pattern =
    Regex.fromStringWith { caseInsensitive = caseInsensitive, multiline = multiline } pattern
        |> Maybe.withDefault Regex.never

plain : String -> Regex.Regex
plain = with False False

found : Regex.Regex -> String -> List ( Int, String, List (Maybe String) )
found regex = Regex.find regex >> List.map (\{ index, match, submatches } -> ( index, match, submatches ))

all : Regex.Regex -> String -> List String
all regex = Regex.find regex >> List.map .match
"""
    shows definitions [
        // From its documentation.
        "Regex.split (plain \" *, *\") \"tom,99,90,85\"", "[\"tom\",\"99\",\"90\",\"85\"]"
        "Regex.replace (plain \"[aeiou]\") (\\_ -> \"\") \"The quick brown fox\"", "\"Th qck brwn fx\""
        "Regex.replace (plain \"\\\\w+\") (.match >> String.reverse) \"deliver mined parts\"", "\"reviled denim strap\""
        "Regex.find (plain \"[a-z]+-(\\\\d+)?\") \"ab-12 c-\"",
        "[{ index = 0, match = \"ab-12\", number = 1, submatches = [Just \"12\"] },"
        + "{ index = 6, match = \"c-\", number = 2, submatches = [Nothing] }]"
        "Regex.splitAtMost 1 (plain \", *\") \"a, b,c\"", "[\"a\",\"b,c\"]"
        "Regex.findAtMost 2 (plain \"[0-9]\") \"1 2 3\" |> List.map .number", "[1,2]"
        "Regex.replaceAtMost 2 (plain \"[0-9]\") (.number >> negate >> String.fromInt) \"7 8 9\"", "\"-1 -2 9\""
        "List.map (Regex.contains (plain \"b$\")) [ \"ab\", \"ab\\n\", \"\" ]", "[True,False,False]"
        "Regex.contains Regex.never \"\"", "False"
        // What .NET takes otherwise.
        "String.words \"( a) * a** [b-a] (?>a) (?<=a)* a{2,1} \\\\ [ (?<n>a)\\\\k\" |> List.filterMap Regex.fromString",
        "[]"
        "all (plain \"\\\\d|\\\\s|\\\\w\") \"٣é1\\u{00A0}_\"", "[\"1\",\"\u00a0\",\"_\"]"
        "all (plain \"\\\\bé?\\\\w+\") \"aé béb\"", "[\"a\",\"b\",\"éb\"]"
        "all (with False True \"^.*$\") \"a\\rb\\nc\"", "[\"a\",\"b\",\"c\"]"
        "all (with True False \"[k-m]é\") \"KÉ \\u{212A}é\"", "[\"KÉ\"]"
        "all (with True False \"\\\\W\") \"k\\u{212A}s\\u{017F}\"", "[\"\u212a\",\"\u017f\"]"
        "found (plain \"(?<year>\\\\d+)-(\\\\d+)\") \"in 2026-12\"", "[(3,\"2026-12\",[Just \"2026\",Just \"12\"])]"
        "found (plain \"(a)|\\\\1b\") \"ab\"", "[(0,\"a\",[Just \"a\"]),(1,\"b\",[Nothing])]"
        "all (plain \"[^]\") \"a\\n\"", "[\"a\",\"\\n\"]"
        "all (plain \"[]|a{|\\\\x41|\\\\u0042|\\\\/\") \"a{AB/\"", "[\"a{\",\"A\",\"B\",\"/\"]"
        // An empty match does not move on, but in a replacement.
        "all (plain \"a*\") \"aab\"", "[\"aa\"]"
        "Regex.replace (plain \"a*\") (\\_ -> \"x\") \"aab\"", "\"xxbx\""
        "Regex.split (plain \"\") \"abc\"", "[\"\",\"abc\"]"
        "[ plain \"a\" == plain \"a\", plain \"a\" == with True False \"a\" ]", "[True,False]"
    ]

[<Fact>]
let ``a page is shown as the HTML that says the same`` () =
    let definitions =
        "div : List (Html.Attribute msg) -> Html msg\ndiv attributes = Html.div attributes []\n\n"
        + "choice : List (Html.Attribute msg) -> String -> Html msg\n"
        + "choice attributes said = Html.option attributes [ Html.text said ]\n"
    shows definitions [
        "Html.p [] [ Html.text \"<b> & 'c' \\\"d\\\"\" ]", "<p>&lt;b&gt; &amp; &#39;c&#39; &quot;d&quot;</p>"
        "Html.br [] []", "<br>"
        "div [ HA.id \"1\", HA.id \"2\", HA.title \"\\\">\" ]", "<div id=\"2\" title=\"&quot;&gt;\"></div>"
        "div [ HA.class \"a\", HA.classList [ ( \"b\", True ), ( \"c\", False ) ], HA.class \"d\" ]",
        "<div class=\"a b d\"></div>"
        "div [ HA.hidden True, HA.hidden False, HA.contenteditable True, HA.spellcheck False ]",
        "<div contentEditable=\"true\" spellcheck=\"false\"></div>"
        "div [ HA.property \"some\" (E.list E.int [ 1 ]), HA.property \"size\" (E.float 1.5) ]",
        "<div size=\"1.5\"></div>"
        "Html.label [ HA.for \"x\", HV.onClick 1 ] [] |> Html.map String.fromInt", "<label for=\"x\"></label>"
        "Html.Keyed.ul [] [ ( \"1\", Html.Lazy.lazy2 (\\a b -> Html.text (a ++ b)) \"x\" \"y\" ) ]", "<ul>xy</ul>"
        // A browser takes these as properties of the element around the text.
        "Html.textarea [ HA.value \"\\n</textarea>\" ] []", "<textarea>\n\n&lt;/textarea&gt;</textarea>"
        "Html.select [ HA.value \"2\" ] [ choice [ HA.selected True ] \"1\", choice [] \"2\" ]",
        "<select><option>1</option><option selected=\"\">2</option></select>"
        // Nothing in a page can start a script.
        "Html.node \"SCRIPT\" [] [ Html.text \"f()\" ]", "<p>f()</p>"
        "div [ HA.attribute \"onclick\" \"f()\", HA.property \"innerHTML\" (E.string \"<b>\") ]",
        "<div data-onclick=\"f()\" data-innerHTML=\"&lt;b&gt;\"></div>"
        "Html.a [ HA.href \"\\u{0001} Java\\nScript:f()\" ] []", "<a href=\"\"></a>"
        "Html.img [ HA.src \"data:text/html,x\" ] []", "<img src=\"\">"
        "Html.node \"style\" [] [ Html.text \"a > b {} </style>\" ]", "<style>a > b {} <\\/style></style>"
        // A browser ignores text as such a property, but not as an attribute.
        "div [ HA.property \"onclick\" (E.string \"f()\"), HA.property \"formaction\" (E.string \"/x\") ]",
        "<div data-onclick=\"f()\" data-formaction=\"/x\"></div>"
        // Inside an svg a browser reads elements in a style too.
        "Html.node \"style\" [] [ Html.text \"<img src=x onerror=f()> (1px <= width) <!--\" ]",
        "<style>< img src=x onerror=f()> (1px <= width) <\\!--</style>"
        "div [ HA.style \"backgroundColor\" \"red\", HA.style \"--Own\" \"1\" ]",
        "<div style=\"background-color:red;--Own:1;\"></div>"
        // One style cannot bring another.
        "div [ HA.style \"color\" \"red\", HA.style \"background\" \"url('a;b')\" ]",
        "<div style=\"color:red;background:url(&#39;a;b&#39;);\"></div>"
        "div ([ \"1;top:0\", \"'\", \"url(\", \"a)\", \"/* \", \"}\", \"\\\\\" ] |> List.map (HA.style \"left\"))",
        "<div></div>"
        "div [ HA.style \"left:0;top\" \"1\" ]", "<div></div>"
        "[ HA.id \"a\", HA.id \"b\", HA.title \"a\" ] |> List.map (\\one -> div [ one ] == div [ HA.id \"a\" ])",
        "[True,False,False]"
    ]

[<Theory>]
[<InlineData("Html.node \"p onclick=f()\" [] []")>]
[<InlineData("Html.node \"!--\" [] []")>]
[<InlineData("Html.node \"\" [] []")>]
[<InlineData("Html.p [ HA.attribute \"x><b\" \"\" ] []")>]
let ``a name that no browser takes is a fault`` part =
    let program = make $"page = {part} |> Debug.toString\n" [ "page" ] None
    let fault = Assert.ThrowsAny<Exception>(fun () -> program.Show("Main", "page") |> ignore)
    Assert.Contains("cannot be the name of", string fault)

[<Fact>]
let ``a page may be very deep`` () =
    shows "deep = List.foldl (\\_ inside -> Html.b [] [ inside ]) (Html.text \"x\") (List.range 1 100000)\n" [
        "Debug.toString deep |> String.length", "700001"
        "deep == Html.map identity deep", "False"
    ]

/// What a program notes down with these services, and a clock that skips the waiting.
let private notes text (add: Services -> Services) =
    let image = Generated.finishedWith library.Value [ mainSource text ] "Main.main"
    let program = Generated.Running image
    let notes = Notes()
    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 60.)
    Assert.Equal(
        0,
        Host
            .Run(program.Program, add (Services.None.With<IClock>(SystemClock()).With<INotes> notes), stop.Token)
            .GetAwaiter()
            .GetResult()
    )
    List.ofSeq notes.Lines

[<Fact>]
let ``files come from and go to whoever runs the program`` () =
    let saved = System.Collections.Concurrent.ConcurrentQueue<string>()
    let file name (text: string) =
        File(
            name,
            "text/plain",
            ReadOnlyMemory(Encoding.UTF8.GetBytes text),
            DateTimeOffset.FromUnixTimeMilliseconds 1234L
        )
    let files =
        { new IFiles with
            member _.Choose(mimes, several, _) =
                Task.FromResult(
                    [|
                        file "a.txt" "\uFEFFhé"
                        if several then file "b.txt" (String.Join(",", mimes))
                    |]
                    :> IReadOnlyList<File>
                )
            member _.Save(name, mime, content, _) =
                saved.Enqueue $"{name} {mime} {Encoding.UTF8.GetString content.Span}"
                Task.CompletedTask
            member _.SaveFrom(url, _) =
                saved.Enqueue url
                Task.CompletedTask
        }
    let text =
        """
type Msg = One File | Many File (List File) | Read String | Done

describe file = File.name file ++ " " ++ File.mime file ++ " " ++ String.fromInt (File.size file) ++ " " ++ String.fromInt (Time.posixToMillis (File.lastModified file))

main : Program () () Msg
main =
    Platform.worker
        { init = \_ -> ( (), Cmd.batch [ File.Select.file [ "text/plain" ] One, File.Select.files [ "image/*", "x/y" ] Many, File.Download.string "c.txt" "text/plain" "cé", File.Download.bytes "d" "" (BE.encode (BE.string "dd")), File.Download.url "/there" ] )
        , update = \msg _ ->
            ( ()
            , case msg of
                One file -> Cmd.batch [ Task.perform (always Done) (Things.note (describe file)), Task.perform Read (Task.map2 (\text url -> text ++ " " ++ url) (File.toString file) (File.toUrl file)), Task.perform (\bytes -> Read (String.fromInt (Bytes.width bytes))) (File.toBytes file) ]
                Many first rest -> Task.perform Read (Task.map (String.join "+") (Task.sequence (List.map File.toString (first :: rest))))
                Read text -> Task.perform (always Done) (Things.note text)
                Done -> Cmd.none
            )
        , subscriptions = \_ -> Sub.none
        }
"""
    let found = notes text (fun services -> services.With<IFiles> files)
    Assert.Equal<string list>(
        [ "6"; "a.txt text/plain 6 1234"; "hé data:text/plain;base64,77u/aMOp"; "hé+image/*,x/y" ] |> List.sort,
        List.sort found
    )
    Assert.Equal<string list>([ "/there"; "c.txt text/plain cé"; "d  dd" ], List.sort (List.ofSeq saved))

let private httpTestPort () =
    match Environment.GetEnvironmentVariable "DOTELM_COMPARE_HTTP_PORT" with
    | null
    | "" ->
        use probe = new Sockets.TcpListener(IPAddress.Loopback, 0)
        probe.Start()
        (probe.LocalEndpoint :?> IPEndPoint).Port
    // Comparison runs need identical Elm input, including the server URL embedded in it.
    | port -> Int32.Parse port

/// A server on this machine that says what it was sent.
let private served (work: string -> 'a) : 'a =
    let port = httpTestPort ()
    use listener = new HttpListener()
    listener.Prefixes.Add $"http://127.0.0.1:{port}/"
    listener.Start()
    let answer (context: HttpListenerContext) = task {
        try
            let request, response = context.Request, context.Response
            use reader = new StreamReader(request.InputStream, Encoding.UTF8)
            let! body = reader.ReadToEndAsync()
            let text =
                match request.Url.AbsolutePath with
                | "/json" -> "\uFEFF{\"n\":[1,2,3]}"
                | "/missing" ->
                    response.StatusCode <- 404
                    "not here"
                | "/big" -> String('x', 200_000)
                | "/moved" ->
                    response.Redirect "/json"
                    ""
                | _ ->
                    $"""{request.HttpMethod} {request.RawUrl} [{request.ContentType}] [{request.Headers["X-A"]}] {body}"""
            if request.Url.AbsolutePath = "/slow" then do! Task.Delay 30_000
            response.AddHeader("X-Two", "b")
            let bytes = Encoding.UTF8.GetBytes text
            response.ContentLength64 <- bytes.LongLength
            do! response.OutputStream.WriteAsync bytes
            response.Close()
        with _ ->
            ()
    }
    Task.Run(
        Func<Task>(fun () -> task {
            try
                while true do
                    let! context = listener.GetContextAsync()
                    answer context |> ignore
            with _ ->
                ()
        })
    )
    |> ignore
    work $"http://127.0.0.1:{port}"

[<Fact>]
let ``requests go to a real server and their answers come back`` () =
    served (fun address ->
        use client = new HttpClient()
        let text =
            "\nroot = \""
            + address
            + "\"\n"
            + """
main : Task x ()
main =
    [ text "GET" "/echo?q=a%20b" [ Http.header "X-A" "1" ] Http.emptyBody
    , text "POST" "/echo" [] (Http.jsonBody (E.object [ ( "a", E.string "é" ) ]))
    , text "PUT" "/echo" [] (Http.stringBody "text/x" "hi")
    , text "POST" "/echo" [] (Http.bytesBody "image/x" (BE.encode (BE.string "png")))
    , text "POST" "/echo" [] (Http.multipartBody [ Http.stringPart "na\"me" "v", Http.bytesPart "file" "image/x" (BE.encode (BE.string "png")) ])
    , Http.task { method = "GET", headers = [], url = root ++ "/json", body = Http.emptyBody, timeout = Nothing, resolver = Http.stringResolver (said (D.decodeString (D.field "n" (D.list D.int)) >> Debug.toString)) }
    , text "GET" "/moved" [] Http.emptyBody
    , Http.task { method = "GET", headers = [], url = root ++ "/missing", body = Http.emptyBody, timeout = Nothing, resolver = Http.bytesResolver (said (Bytes.width >> String.fromInt)) }
    , Http.task { method = "GET", headers = [], url = root ++ "/slow", body = Http.emptyBody, timeout = Just 200, resolver = Http.stringResolver (said identity) }
    , Http.task { method = "GET", headers = [], url = "http://127.0.0.1:1/", body = Http.emptyBody, timeout = Nothing, resolver = Http.stringResolver (said identity) }
    , Http.task { method = "GET", headers = [], url = "not a url", body = Http.emptyBody, timeout = Nothing, resolver = Http.stringResolver (said identity) }
    ]
        |> List.map (Task.onError Task.succeed >> Task.andThen Things.note)
        |> Task.sequence
        |> Task.map (always ())

text : String -> String -> List Http.Header -> Http.Body -> Task String String
text method path headers body =
    Http.task { method = method, headers = headers, url = root ++ path, body = body, timeout = Just 10000, resolver = Http.stringResolver (said identity) }

said : (body -> String) -> Http.Response body -> Result String String
said show response =
    case response of
        Http.BadUrl_ url -> Err ("bad " ++ url)
        Http.Timeout_ -> Err "timeout"
        Http.NetworkError_ -> Err "network"
        Http.BadStatus_ meta body -> Err (String.fromInt meta.statusCode ++ " " ++ show body)
        Http.GoodStatus_ meta body -> Ok (String.dropLeft (String.length root) meta.url ++ " " ++ String.fromInt meta.statusCode ++ meta.statusText ++ " " ++ Maybe.withDefault "?" (Dict.get "x-two" meta.headers) ++ " " ++ show body)
"""
        let found = notes text (fun services -> services.With<IHttp>(SystemHttp client))
        let boundary = "----ElmFormBoundary0000000000000000"
        let expected = [
            "/echo?q=a%20b 200OK b GET /echo?q=a%20b [] [1] "
            "/echo 200OK b POST /echo [application/json] [] {\"a\":\"é\"}"
            "/echo 200OK b PUT /echo [text/x] [] hi"
            "/echo 200OK b POST /echo [image/x] [] png"
            $"/echo 200OK b POST /echo [multipart/form-data; boundary={boundary}] [] --{boundary}\r\nContent-Disposition: form-data; name=\"na%%22me\"\r\n\r\nv\r\n--{boundary}\r\nContent-Disposition: form-data; name=\"file\"; filename=\"blob\"\r\nContent-Type: image/x\r\n\r\npng\r\n--{boundary}--\r\n"
            "/json 200OK b Ok [1,2,3]"
            "/json 200OK b {\"n\":[1,2,3]}"
            "404 8"
            "timeout"
            "network"
            "bad not a url"
        ]
        Assert.Equal<string list>(expected, found))

[<Fact>]
let ``a program follows its requests, and can cancel one`` () =
    served (fun address ->
        use client = new HttpClient()
        let text =
            "\nroot = \""
            + address
            + "\"\n"
            + """
type Msg = Got (Result Http.Error String) | Listed (Result Http.Error (List Int)) | Known (Result Http.Error ()) | Told Http.Progress | Slow (Result Http.Error ()) | Stop | Noted

type alias Model = { done : Int, all : Int, seen : Int }

main : Program () Model Msg
main =
    Platform.worker
        { init = \_ ->
            ( { done = 0, all = 0, seen = 0 }
            , Cmd.batch
                [ Http.request { method = "GET", headers = [], url = root ++ "/big", body = Http.emptyBody, expect = Http.expectString Got, timeout = Nothing, tracker = Just "big" }
                , Http.get { url = root ++ "/json", expect = Http.expectJson Listed (D.field "n" (D.list D.int)) }
                , Http.post { url = root ++ "/missing", body = Http.emptyBody, expect = Http.expectWhatever Known }
                , Cmd.map identity (Http.request { method = "GET", headers = [], url = root ++ "/slow", body = Http.emptyBody, expect = Http.expectWhatever Slow, timeout = Nothing, tracker = Just "slow" })
                , Task.perform (always Stop) (Process.sleep 300)
                ]
            )
        , update = \msg model ->
            case msg of
                Told (Http.Receiving { received, size }) -> ( { model | all = received, seen = Maybe.withDefault 0 size }, Cmd.none )
                Told (Http.Sending _) -> ( model, Cmd.none )
                Stop -> ( model, Http.cancel "slow" )
                Got result -> finish model ("big " ++ String.fromInt (String.length (Result.withDefault "" result)) ++ " " ++ String.fromInt model.all ++ " " ++ String.fromInt model.seen)
                Listed result -> finish model (Debug.toString result)
                Known result -> finish model (Debug.toString result)
                Slow result -> finish model ("slow " ++ Debug.toString result)
                Noted -> ( model, Cmd.none )
        , subscriptions = \model -> if model.done < 3 then Http.track "big" Told else Sub.none
        }

finish model text = ( { model | done = model.done + 1 }, Task.perform (always Noted) (Things.note text) )
"""
        let found = notes text (fun services -> services.With<IHttp>(SystemHttp client))
        Assert.Equal<string list>([ "Err (BadStatus 404)"; "Ok [1,2,3]"; "big 200000 200000 200000" ], List.sort found))

/// Reports a hundred times and answers at once.
type private QuickHttp() =
    interface IHttp with
        member _.Send(_, _, received, _) =
            for count in 1L .. 100L do
                received.Invoke(count, Nullable 100L)
            Task.FromResult(HttpResult.Answer("http://x/", 200, "OK", [||], ReadOnlyMemory.Empty) :> HttpResult)

[<Fact>]
let ``all progress is heard before the result, as in Elm`` () =
    let text =
        """
type Msg = Told Http.Progress | Came (Result Http.Error ()) | Noted

main : Program () { seen : Int, ended : Bool } Msg
main =
    Platform.worker
        { init = \_ ->
            ( { seen = 0, ended = False }
            , Http.request
                { method = "GET"
                , headers = []
                , url = "http://x/"
                , body = Http.emptyBody
                , expect = Http.expectWhatever Came
                , timeout = Nothing
                , tracker = Just "x"
                }
            )
        , update = \msg model ->
            case msg of
                Told (Http.Receiving { received }) -> ( { model | seen = received }, Cmd.none )
                Told _ -> ( model, Cmd.none )
                Came _ ->
                    ( { model | ended = True }
                    , Task.perform (always Noted) (Things.note (String.fromInt model.seen))
                    )
                Noted -> ( model, Cmd.none )
        , subscriptions = \model -> if model.ended then Sub.none else Http.track "x" Told
        }
"""
    Assert.Equal<string list>([ "100" ], notes text (fun services -> services.With<IHttp>(QuickHttp())))

/// Reports progress as soon as its request was cancelled, which is when a real connection may still have some to tell.
type private LateHttp() =
    interface IHttp with
        member _.Send(_, _, received, stop) = task {
            try
                do! Task.Delay(Timeout.Infinite, stop)
            with :? OperationCanceledException ->
                received.Invoke(7L, Nullable())
            return HttpResult.NetworkError() :> HttpResult
        }

[<Fact>]
let ``nothing is heard of a request after it was cancelled`` () =
    let text =
        """
type Msg = Told Http.Progress | Came (Result Http.Error ()) | Stop | End | Noted

main : Program () Bool Msg
main =
    Platform.worker
        { init = \_ ->
            ( False
            , Cmd.batch
                [ Http.request { method = "GET", headers = [], url = "http://x/", body = Http.emptyBody, expect = Http.expectWhatever Came, timeout = Nothing, tracker = Just "x" }
                , Task.perform (always Stop) (Process.sleep 50)
                ]
            )
        , update = \msg ended ->
            case msg of
                Told _ -> ( ended, note "told" )
                Came _ -> ( ended, note "came" )
                Stop -> ( ended, Cmd.batch [ Http.cancel "x", Task.perform (always End) (Process.sleep 100) ] )
                End -> ( True, note "end" )
                Noted -> ( ended, Cmd.none )
        , subscriptions = \ended -> if ended then Sub.none else Http.track "x" Told
        }

note text = Task.perform (always Noted) (Things.note text)
"""
    Assert.Equal<string list>([ "end" ], notes text (fun services -> services.With<IHttp>(LateHttp())))

/// With few names it looks through them, and with more it has a table. .NET's own has the same meaning.
[<Fact>]
let ``values by name keep their order through any changes`` () =
    for seed in 1..200 do
        let random = Random seed
        let own, known = InOrder<int>(), OrderedDictionary<string, int>()
        for step in 1..60 do
            let name = $"name {random.Next 16}"
            let mutable was, before = 0, 0
            let one, other =
                match random.Next 4 with
                | 0 -> own.Remove(name, &was), known.Remove(name, &before)
                | 1 -> own.TryGetValue(name, &was), known.TryGetValue(name, &before)
                | _ ->
                    own[name] <- step
                    known[name] <- step
                    true, true
            Assert.Equal<struct (bool * int)>(struct (other, before), struct (one, was))
            Assert.Equal<KeyValuePair<string, int>>(known, own)
            Assert.Equal(known.Count, own.Count)
