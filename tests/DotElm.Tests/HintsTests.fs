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

[<Theory>]
[<InlineData("import Task",
             "f : Task Never Int\nf = Task.succeed 1",
             "Write Task.Task, or expose Task where that module is imported.")>]
[<InlineData("import Json.Decode as Decode",
             "f : Decoder Int\nf = Decode.int",
             "Write Decode.Decoder, or expose Decoder where that module is imported.")>]
[<InlineData("", "f : Dict Int Int -> Int\nf _ = 1", "Add this line to the imports: import Dict exposing (Dict)")>]
[<InlineData("", "f : Main\nf = 1", "Define the name or import it explicitly.")>]
[<InlineData("import Services", "f : Services\nf = 1", "Define the name or import it explicitly.")>]
[<InlineData("", "f : Dictionary\nf = 1", "Define the name or import it explicitly.")>]
[<InlineData("import Task", "f = mapError", "Write the one that you mean: Result.mapError, Task.mapError.")>]
[<InlineData("import Dict as Table",
             "f = insert 1 2",
             "Write Table.insert, or expose insert where that module is imported.")>]
[<InlineData("import Services", "f = Offline", "Write Services.Offline.")>]
[<InlineData("", "f = nothingLikeIt", "Define the name or import it explicitly.")>]
let ``a name that an import has says how to write it`` (import: string, body: string, hint: string) =
    let program = moduleOf $"module Main exposing (..)\n\n{import}\n\n{body}\n"
    let found = errorsOf [ services; program ] |> List.map (fun error -> error.Code, error.Hint)
    Assert.Equal<(string * string) list>([ "R001", hint ], found)
