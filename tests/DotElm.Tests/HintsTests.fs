/// What an error advises when it can tell what was meant.
module DotElm.Tests.HintsTests

open DotElm.Tests.Libraries
open Xunit

let private services = moduleOf "module Services exposing (Problem(..))\n\ntype Problem = Offline | Held\n"

let private hints import body =
    let program = moduleOf $"module Main exposing (..)\n\n{import}\n\ntype Outcome = Accepted | Held\n\n{body}\n"
    errorsOf [ services; program ] |> List.map (fun error -> error.Code, error.Range.Start.Line, error.Hint)

let private hidden written =
    $"There are two cases called Held: your own, and {written}. A bare Held means your own. "
    + $"Write {written} for the other, or give yours another name."

let private usual = "Change this expression to match the expected type."

[<Theory>]
[<InlineData("import Services exposing (Problem(..))", "Services.Held")>]
[<InlineData("import Services as Office exposing (..)", "Office.Held")>]
let ``a case that hides an imported one says so where it doesn't fit`` (import: string, written: string) =
    let inPattern =
        "outcome : Problem -> Outcome\noutcome problem =\n"
        + "    case problem of\n        Offline -> Accepted\n        Held -> Held"
    let inValue = "problem : Problem\nproblem =\n    Held"
    Assert.Equal<(string * int * string) list>([ "T001", 11, hidden written ], hints import inPattern)
    Assert.Equal<(string * int * string) list>([ "T001", 9, hidden written ], hints import inValue)

[<Fact>]
let ``a case that hides nothing keeps the usual advice`` () =
    let body = "number : Int\nnumber =\n    Held"
    Assert.Equal<(string * int * string) list>([ "T001", 9, usual ], hints "import Services exposing (Problem)" body)

[<Theory>]
[<InlineData("pair : ( Int, String )\npair = Tuple.pair 1", "This still needs 1 more argument: a.")>]
[<InlineData("size : Int\nsize = max", "This still needs 2 more arguments: comparable, comparable.")>]
[<InlineData("size : Int\nsize = String.toInt", "Change this expression to match the expected type.")>]
[<InlineData("size : Int -> Int\nsize = max", "Change this expression to match the expected type.")>]
let ``a function where its result belongs says what it still needs`` (body: string, hint: string) =
    let found = errorsOf [ moduleOf $"module Main exposing (..)\n\n{body}\n" ]
    Assert.Equal<string list>([ hint ], found |> List.map _.Hint)
