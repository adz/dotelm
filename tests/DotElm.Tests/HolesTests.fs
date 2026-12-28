/// `_` where a value belongs: the compiler says what is missing there, and what could be written.
module DotElm.Tests.HolesTests

open DotElm.Tests.Libraries
open Xunit

let private order =
    "type alias Order =\n    { sum : Int, tax : Int, name : String }\n\n\nlimit : Int\nlimit =\n    10\n\n\n"

/// What each error says: its code, what it expects, what it found, and its advice.
let private said body =
    errorsOf [ moduleOf $"module Main exposing (..)\n\n\n{order}{body}\n" ]
    |> List.map (fun error -> error.Code, error.Expected, error.Found, error.Hint)

let private nothingFits = "Write a value of this type for the _."

[<Theory>]
[<InlineData("f : Order -> Int\nf order =\n    order.sum + _", "Int", "order.sum : Int, order.tax : Int, limit : Int")>]
[<InlineData("f : Order -> String\nf order =\n    String.fromInt _",
             "Int",
             "order.sum : Int, order.tax : Int, limit : Int")>]
[<InlineData("f : Bool -> Int\nf isLate =\n    if _ then\n        1\n\n    else\n        2", "Bool", "isLate : Bool")>]
[<InlineData("f : Order -> Order\nf order =\n    { order | name = _ }", "String", "order.name : String")>]
[<InlineData("f : Order -> String\nf order =\n    $\"Order {_}\"", "String", "order.name : String")>]
let ``a gap says its type and what fits`` (body: string, expected: string, fits: string) =
    Assert.Equal<(string * string * string * string) list>(
        [ "T006", expected, "a gap", $"These fit: {fits}." ],
        said body
    )

let private lines = String.concat "\n"

[<Fact>]
let ``a gap in a branch can have what its pattern names`` () =
    let body =
        lines [
            "f : Int -> Maybe Int"
            "f n ="
            "    case n of"
            "        0 ->"
            "            Nothing"
            ""
            "        other ->"
            "            Just _"
        ]
    let fits = "These fit: n : Int, other : Int, limit : Int."
    Assert.Equal<(string * string * string * string) list>([ "T006", "Int", "a gap", fits ], said body)

[<Fact>]
let ``what is defined around a gap is no answer, and what is defined beside it is`` () =
    let body =
        lines [
            "f : Int -> Int"
            "f n ="
            "    let"
            "        twice ="
            "            n * 2"
            ""
            "        more : Int"
            "        more ="
            "            _"
            "    in"
            "    more"
        ]
    let fits = "These fit: n : Int, twice : Int, limit : Int."
    Assert.Equal<(string * string * string * string) list>([ "T006", "Int", "a gap", fits ], said body)

[<Theory>]
[<InlineData("f : List Int -> List String\nf numbers =\n    List.map _ numbers", "Int -> String")>]
[<InlineData("f =\n    _", "a value of any type")>]
let ``a gap that nothing fits says only its type`` (body: string, expected: string) =
    Assert.Equal<(string * string * string * string) list>([ "T006", expected, "a gap", nothingFits ], said body)

[<Fact>]
let ``each gap is told, and nothing else is wrong because of them`` () =
    let body =
        lines [
            "f : Order -> Result String Int"
            "f order ="
            "    if _ then"
            "        Ok (g _)"
            ""
            "    else"
            "        Err _"
            ""
            ""
            "g n ="
            "    n + _"
        ]
    let expected = said body |> List.map (fun (_, expected, _, _) -> expected)
    Assert.Equal<string list>([ "Bool"; "Int"; "String"; "number" ], expected)

[<Fact>]
let ``only the first values are told when many fit`` () =
    let fields = [ for number in 1..12 -> $"a{number} : Int" ] |> String.concat ", "
    let _, _, _, hint = said $"f : {{ {fields} }} -> Int\nf r =\n    _" |> List.exactlyOne
    Assert.Equal(8, hint.Split(" : Int").Length - 1)
    Assert.EndsWith(" and others.", hint)
