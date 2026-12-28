/// Texts with values in them: `$"Order {number}"`.
module DotElm.Tests.TextTests

open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private errors body =
    errorsOf [ moduleOf $"module Main exposing (..)\n\n{body}\n" ]
    |> List.map (fun error -> error.Code, error.Expected, error.Found)

let private wanted = "String, Int, Float or Char in a text"

[<Theory>]
[<InlineData("line : Int -> String\nline n =\n    $\"Order {n}: {'c'} {2.5} {{n}}\"")>]
[<InlineData("line : String -> String\nline name =\n    $\"{String.join \", \" [ name, $\"{1}\" ]}\"")>]
[<InlineData("line : { a : Int } -> String\nline r =\n    $\"{r.a} { { r | a = 2 }.a}\"")>]
// Nothing else says what these are.
[<InlineData("numbers =\n    List.map (\\n -> $\"{n + 1}\") [ 1, 2 ]")>]
[<InlineData("hi : String -> String\nhi =\n    greet\n\ngreet name =\n    $\"Hi {name}\"")>]
let ``a text takes values of the four types that have a text`` (body: string) =
    Assert.Equal<(string * string * string) list>([], errors body)

[<Theory>]
[<InlineData("line : List Int -> String\nline n =\n    $\"{n}\"", "List Int")>]
[<InlineData("line : Bool -> String\nline n =\n    $\"{n}\"", "Bool")>]
[<InlineData("line : a -> String\nline n =\n    $\"{n}\"", "a")>]
let ``a value of another type is refused`` (body: string, found: string) =
    Assert.Equal<(string * string * string) list>([ "T005", wanted, found ], errors body)

[<Fact>]
let ``the formatter keeps a text with values and lays out what is around it`` () =
    let format text =
        let outcome = Format.formatText (TestSurroundings.current ()).Formatter text |> Host.get
        Assert.Equal((None, None), (outcome.Problem, outcome.Left))
        outcome.Text
    let formatted = format "module A exposing (..)\nline n = [ $\"a  {String.join \", \" [ $\"{n}\" ]}\",  \"b\" ]\n"
    let expected = "module A exposing (..)\n\n\nline n =\n    [ $\"a  {String.join \", \" [ $\"{n}\" ]}\", \"b\" ]\n"
    Assert.Equal(expected, formatted)
    Assert.Equal(formatted, format formatted)

[<Fact>]
let ``a text with values becomes the same as its parts joined`` () =
    let body =
        [
            "line : Int -> Float -> Char -> String -> String"
            "line n weight mark name ="
            "    $\"{n}: {name}, {weight} kg {mark} {{x}} \\u{0041}\""
            ""
            "shown ="
            "    [ line -7 2.5 'c' \"é\", $\"\", $\"{\"\"}\", $\"{1}{2}\""
            "    , $\"{String.join \"+\" [ $\"{1 + 1}\", \"b\" ]}\" ]"
        ]
        |> String.concat "\n"
    let program = Generated.running [ moduleOf $"module Main exposing (..)\n\n{body}\n" ]
    Assert.Equal("""["-7: é, 2.5 kg c {x} A","","","12","2+b"]""", program.Show("Main", "shown"))
