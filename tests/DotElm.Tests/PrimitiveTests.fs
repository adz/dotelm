/// What the functions of elm/core that have no Elm body do, where elm/core's own tests do not say.
module DotElm.Tests.PrimitiveTests

open System
open DotElm.Tests.Generated
open DotElm.Tests.Libraries
open Xunit

/// Runs one program that lists many answers.
let private answers (imports, cases: (string * string) list) =
    let body = String.Join("\n    , ", [ for expression, _ in cases -> $"Debug.toString ({expression})" ])
    let running =
        running [
            source
                "M"
                $"module M exposing (it)\n{imports}\nbig = 9223372036854775807\nsmall = -9223372036854775808\nnan = 0 / 0\nit =\n    [ {body}\n    ]"
        ]
    let value, _ = running.Value("M", "it")
    let found = (value :?> DotElm.ElmList<string>).ToArray() |> List.ofArray
    let wrong = [
        for (expression, expected), found in List.zip cases found do
            if expected <> found then $"{expression}: expected {expected}; found {found}"
    ]
    Assert.True(wrong.IsEmpty, String.Join("\n", wrong))

[<Fact>]
let ``JSON escapes either half of a pair of surrogates`` () =
    let running =
        program
            """
import Json.Encode as Encode

it =
    [ String.slice 0 1 "😀", String.slice 1 2 "😀", "😀" ]
        |> List.map (Encode.string >> Encode.encode 0)
"""
    let value, _ = running.Value("M", "it")
    let found = (value :?> DotElm.ElmList<string>).ToArray()
    Assert.Equal<string list>([ "\"\\ud83d\""; "\"\\ude00\""; "\"😀\"" ], List.ofArray found)

[<Fact>]
let ``a character changes case only into one other`` () =
    answers (
        "import Char",
        [
            "Char.toUpper 'ſ'", "'S'"
            "Char.toUpper 'ı'", "'I'"
            "Char.toUpper 'ß'", "'ß'"
            "Char.toUpper 'ᾀ'", "'ᾀ'"
            "Char.toLower 'İ'", "'İ'"
            "Char.toLower 'Σ'", "'σ'"
            "Char.toLower '𐐀'", "'𐐨'"
        ]
    )

[<Fact>]
let ``every character changes case as in JavaScript`` () =
    let checksum (change: Text.Rune -> Text.Rune) =
        let mutable hash = 2166136261u
        for code in 0..0x10FFFF do
            if Text.Rune.IsValid code then hash <- (hash ^^^ uint32 (change (Text.Rune code)).Value) * 16777619u
        hash
    // Unicode 17 JavaScript casing of every scalar, keeping inputs whose results have several scalars.
    Assert.Equal(2368646186u, checksum DotElm.Core.Strings.ToUpper)
    Assert.Equal(2500559573u, checksum DotElm.Core.Strings.ToLower)

[<Fact>]
let ``a text of any one character changes case as in JavaScript`` () =
    let checksum (change: string -> string) =
        let mutable hash = 2166136261u
        for code in 0..0x10FFFF do
            if Text.Rune.IsValid code then
                let mutable number = 7
                for rune in (change ((Text.Rune code).ToString())).EnumerateRunes() do
                    number <- (number * 31 + rune.Value) % 16777213
                hash <- (hash ^^^ uint32 number) * 16777619u
        hash
    // Unicode 17, where a text can become longer.
    Assert.Equal(137831421u, checksum DotElm.Core.Strings.ToUpper)
    Assert.Equal(673837841u, checksum DotElm.Core.Strings.ToLower)

let private wholeNumbers =
    "import Bitwise",
    [
        "big - 1 + 1", "9223372036854775807"
        "small + 1 - 1", "-9223372036854775808"
        "small + big", "-1"
        "big + small", "-1"
        "0 - big - 1", "-9223372036854775808"
        "3037000499 * 3037000499", "9223372030926249001"
        "small * 1", "-9223372036854775808"
        "-4611686018427387904 * 2", "-9223372036854775808"
        "-3 * 4", "-12"
        "big * -1", "-9223372036854775807"
        "7 // 0", "0"
        "small // 0", "0"
        "-7 // 2", "-3"
        "small // 2", "-4611686018427387904"
        "big // -1", "-9223372036854775807"
        "small // small", "1"
        "modBy 4 -5", "3"
        "modBy -4 5", "-3"
        "modBy -4 -5", "-1"
        "modBy -1 small", "0"
        "modBy small 5", "-9223372036854775803"
        "modBy small -5", "-5"
        "modBy big small", "9223372036854775806"
        "modBy 5 0", "0"
        "remainderBy 4 -5", "-1"
        "remainderBy -1 small", "0"
        "remainderBy small -5", "-5"
        "2 ^ 62", "4611686018427387904"
        "-2 ^ 63", "-9223372036854775808"
        "0 ^ 0", "1"
        "-1 ^ 9223372036854775807", "-1"
        "7 ^ 1", "7"
        "3 ^ 39", "4052555153018976267"
        "abs (small + 1)", "9223372036854775807"
        "clamp 1 3 big", "3"
        "compare small big", "LT"
        "Bitwise.and 4294967295 -1", "-1"
        "Bitwise.or 4294967296 1", "1"
        "Bitwise.xor 5 1", "4"
        "Bitwise.complement 0", "-1"
        "Bitwise.shiftLeftBy 31 1", "-2147483648"
        "Bitwise.shiftLeftBy 32 1", "1"
        "Bitwise.shiftRightBy 1 -2", "-1"
        "Bitwise.shiftRightZfBy 0 -1", "4294967295"
        "Bitwise.shiftRightZfBy 1 -1", "2147483647"
    ]

[<Fact>]
let ``whole numbers up to their ends`` () = answers wholeNumbers

[<Fact>]
let ``whole numbers that do not fit are faults`` () =
    let wrong = [
        for expression in
            [
                "9223372036854775807 + 1"
                "-9223372036854775808 + -1"
                "-9223372036854775808 - 1"
                "9223372036854775807 - -1"
                "0 - -9223372036854775808"
                "-9223372036854775808 * -1"
                "-1 * -9223372036854775808"
                "3037000500 * 3037000500"
                "4611686018427387904 * 2"
                "-9223372036854775808 // -1"
                "2 ^ 63"
                "-2 ^ 64"
                "2 ^ -1"
                "10 ^ 19"
                "abs -9223372036854775808"
                "negate -9223372036854775808"
                "modBy 0 1"
                "remainderBy 0 1"
                "round (0 / 0)"
                "floor (1 / 0)"
                "ceiling 9.3e18"
                "truncate -1.0e19"
                "round 9223372036854775808.0"
            ] do
            try
                let found = (program $"it : Int\nit = {expression}").Show("M", "it")
                $"{expression} gave {found}"
            with :? DotElm.ElmFault as fault when fault.Code.StartsWith "F00" && fault.Calls |> Seq.contains "M.it" ->
                ()
    ]
    Assert.Equal("", String.Join("\n", wrong))

let private fractions =
    "",
    [
        "0.1 + 0.2", "0.30000000000000004"
        "1 / 3", "0.3333333333333333"
        "100.0", "100"
        "1.0e21", "1e+21"
        "1.0e20", "100000000000000000000"
        "123456789012345680000.0", "123456789012345680000"
        "1.5e300", "1.5e+300"
        "1.0e-6", "0.000001"
        "1.0e-7", "1e-7"
        "1.25e-7", "1.25e-7"
        "5.0e-324", "5e-324"
        "1.7976931348623157e308", "1.7976931348623157e+308"
        "1.0e23", "1e+23"
        "-0.0", "0"
        "1 / -0.0", "-Infinity"
        "nan", "NaN"
        "-1.5", "-1.5"
        "toFloat big", "9223372036854776000"
        "round 2.5", "3"
        "round -2.5", "-2"
        "round -2.6", "-3"
        "round 0.49999999999999994", "0"
        "round 4503599627370497.0", "4503599627370497"
        "round -9223372036854775808.0", "-9223372036854775808"
        "floor -0.5", "-1"
        "ceiling -0.5", "0"
        "truncate -1.9", "-1"
        "2 ^ 0.5", "1.4142135623730951"
        "2 ^ -1.0", "0.5"
        "1 ^ (1 / 0)", "NaN"
        "nan == nan", "False"
        "nan /= nan", "True"
        "0.0 == -0.0", "True"
        "compare nan 1", "GT"
        "compare 1 nan", "GT"
        "[ nan ] == [ nan ]", "False"
        "List.sort [ 3, -1, 2.5 ]", "[-1,2.5,3]"
        "isNaN nan", "True"
        "isInfinite (1 / 0)", "True"
        "logBase 10 1000 |> round", "3"
        "atan2 1 -1 * 4 / pi", "3"
        "String.toFloat \"1e3\"", "Just 1000"
        "String.toFloat \".5\"", "Just 0.5"
        "String.toFloat \"5.\"", "Just 5"
        "String.toFloat \"+1\"", "Just 1"
        "String.toFloat \"-Infinity\"", "Just -Infinity"
        "String.toFloat \"\"", "Nothing"
        "String.toFloat \" 1\"", "Nothing"
        "String.toFloat \"0x1\"", "Nothing"
        "String.toFloat \"1,000\"", "Nothing"
        "String.toFloat \".\"", "Nothing"
        "String.toFloat \"e5\"", "Nothing"
        "String.toFloat \"NaN\"", "Nothing"
        "String.toInt \"+12\"", "Just 12"
        "String.toInt \"-9223372036854775808\"", "Just -9223372036854775808"
        "String.toInt \"9223372036854775808\"", "Nothing"
        "String.toInt \"-\"", "Nothing"
        "String.toInt \"1.0\"", "Nothing"
    ]

[<Fact>]
let ``fractions as ECMAScript has them`` () = answers fractions

let private texts =
    "import Char",
    [
        "String.length \"a😀b\"", "4"
        "String.toList \"a😀b\"", "['a','😀','b']"
        "String.reverse \"a😀b\"", "\"b😀a\""
        "String.foldr (::) [] \"a😀\"", "['a','😀']"
        "String.uncons \"😀b\"", "Just ('😀',\"b\")"
        "String.toList (String.left 2 \"a😀\")", "['a','\uFFFD']"
        "String.slice 1 -1 \"hello\"", "\"ell\""
        "String.slice 3 1 \"hello\"", "\"\""
        "String.slice -99 99 \"hi\"", "\"hi\""
        "Char.toCode '😀'", "128512"
        "Char.fromCode 55296", "'\uFFFD'"
        "Char.fromCode -1", "'\uFFFD'"
        "Char.fromCode 1114112", "'\uFFFD'"
        "String.toUpper \"straße ﬁ\"", "\"STRASSE FI\""
        "String.toLower \"ΟΔΟΣ Σ ΟΣΑ İ\"", "\"οδος σ οσα i\u0307\""
        "String.toUpper \"iı\"", "\"II\""
        "Char.toUpper 'ß'", "'ß'"
        "Char.toUpper '𐐨'", "'𐐀'"
        "String.words \"  a\\tb\\n c \"", "[\"a\",\"b\",\"c\"]"
        "String.words \"\"", "[\"\"]"
        "String.lines \"a\\r\\nb\\rc\\n\"", "[\"a\",\"b\",\"c\",\"\"]"
        "String.trim \"\\u{FEFF}\\u{00A0}x\\u{0085}\"", "\"x\u0085\""
        "String.split \"\" \"abc\"", "[\"a\",\"b\",\"c\"]"
        "String.split \",\" \"a,,b\"", "[\"a\",\"\",\"b\"]"
        "String.indexes \"aa\" \"aaaa\"", "[0,2]"
        "String.indexes \"\" \"a\"", "[]"
        "String.contains \"\" \"\"", "True"
        "compare \"a\" \"B\"", "GT"
        "compare \"a\" \"ab\"", "LT"
        "compare '😀' '\\u{E000}'", "LT"
        "compare \"😀\" \"\\u{E000}\"", "LT"
        "compare '\\u{E000}' '\\u{D7FF}'", "GT"
        "'\\''", "'\\''"
        "\"\\\"\\\\\\t\"", "\"\\\"\\\\\\t\""
        "Just ' '", "Just (' ')"
    ]

[<Fact>]
let ``text in whole characters`` () = answers texts

let private halfPairs =
    "",
    [
        "String.foldr (\\_ n -> n + 1) 0 (String.dropLeft 1 \"😀\")", "1"
        "String.any (always False) (String.dropLeft 1 \"😀\")", "False"
        "String.all (always True) (String.dropLeft 1 \"😀\")", "True"
        "String.foldr (::) [] (String.dropLeft 1 \"😀\")", "['\uFFFD']"
    ]

[<Fact>]
let ``janitor core pr-1137 terminates on a leading isolated low surrogate`` () = answers halfPairs

let private predicates =
    "import Char",
    [
        "Char.isUpper 'Σ'", "False"
        "Char.isLower 'π'", "False"
        "Char.isAlpha 'π'", "False"
        "Char.isAlphaNum 'π'", "False"
        "Char.isUpper 'A' && Char.isLower 'z' && Char.isAlphaNum '7'", "True"
    ]

[<Fact>]
let ``janitor Unicode classification changes do not change official ASCII predicates`` () = answers predicates

let private collections =
    "import Array\nimport Dict\nimport Set",
    [
        "Dict.fromList [ ( 1, 'a' ), ( 2, 'b' ), ( 3, 'c' ) ] == Dict.fromList [ ( 3, 'c' ), ( 2, 'b' ), ( 1, 'a' ) ]",
        "True"
        "Dict.remove 2 (Dict.fromList [ ( 1, 'a' ), ( 2, 'b' ) ]) == Dict.singleton 1 'a'", "True"
        "Dict.singleton 1 'a' == Dict.singleton 1 'b'", "False"
        "Just (Dict.fromList [ ( 2, \"b\" ), ( 1, \"a\" ) ])", "Just (Dict.fromList [(1,\"a\"),(2,\"b\")])"
        "{ s = Set.fromList [ 2, 1, 2 ] }", "{ s = Set.fromList [1,2] }"
        "Array.push 3 (Array.fromList [ 1, 2 ]) == Array.fromList [ 1, 2, 3 ]", "True"
        "Array.set 0 9 (Array.fromList [ 1, 2 ])", "Array.fromList [9,2]"
        "(\\a -> ( Array.set 40 -1 a |> Array.get 40, Array.get 40 a )) (Array.initialize 100 identity)",
        "(Just -1,Just 40)"
        "Array.length (Array.initialize 100000 identity)", "100000"
        "Array.foldl (+) 0 (Array.initialize 100000 identity)", "4999950000"
        "List.sortBy Tuple.second [ ( 1, 'b' ), ( 2, 'a' ), ( 3, 'b' ), ( 4, 'a' ) ]",
        "[(2,'a'),(4,'a'),(1,'b'),(3,'b')]"
        "List.sortWith (\\_ _ -> GT) [ 1, 2, 3, 4, 5 ] |> List.length", "5"
        "List.sort [ ( 2, \"a\" ), ( 1, \"b\" ), ( 1, \"a\" ) ]", "[(1,\"a\"),(1,\"b\"),(2,\"a\")]"
        "compare [ 1, 2 ] [ 1 ]", "GT"
        "[ [ 1 ], [] ] |> List.sort", "[[],[1]]"
        "List.map5 (\\a b c d e -> a + b + c + d + e) [ 1 ] [ 2 ] [ 3 ] [ 4 ] [ 5, 6 ]", "[15]"
        "List.range 1 100000 == List.range 1 100000", "True"
    ]

[<Fact>]
let ``collections are what they hold`` () = answers collections

[<Fact>]
let ``deep values are compared and shown`` () =
    let deep = "type Deep = End | Deep Deep\nmake n inner = if n == 0 then inner else make (n - 1) (Deep inner)\n"
    shows "(True,False)" (deep + "it = ( make 1000000 End == make 1000000 End, make 1000000 End == make 999999 End )")
    shows "2333332" (deep + "it = String.length (Debug.toString (make 333333 End))")
    // A difference that comes first hides the functions after it, and one that comes later does not.
    shows "False" "it = ( 1, \\x -> x ) == ( 2, \\x -> x )"
    Assert.Contains("F005", fault "it = ( \\x -> x, 1 ) == ( \\x -> x, 2 )")

/// All of these, with their imports, for native programs.
let known = [ wholeNumbers; fractions; texts; halfPairs; predicates; collections ]
