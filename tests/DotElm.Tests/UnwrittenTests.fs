/// The lines that `dotelm check` asks for: a signature at the top level, and the effects of what others can reach.
module DotElm.Tests.UnwrittenTests

open DotElm.Tests.Libraries
open Xunit

let private lines = String.concat "\n"

let private files =
    moduleOf (
        lines [
            "foreign module Files exposing (read)"
            "import Task exposing (Task)"
            "read : String -> Task String String"
        ]
    )

let private shop =
    moduleOf (
        "module Shop exposing (Line, Colour(..))\n\n\n"
        + "type alias Line =\n    { count : Int }\n\n\ntype Colour\n    = Red\n"
    )

let private asked = { own with IsLibrary = true; Unwritten = DotElm.Cli.Settings.Unwritten.Refused }

let private header =
    "module Main exposing (main, open)\n\nimport Dict\nimport Files\n"
    + "import Shop as S exposing (Colour)\nimport Task\n\n\n"

/// The code, the line in `body`, and the text to add.
let private said library body =
    errorsWith library [ files; shop; moduleOf $"{header}main = 1\n\n\nopen = 1\n\n\n{body}\n" ]
    |> List.filter (fun error -> error.Range.Start.Line > 14)
    |> List.map (fun error -> error.Code, error.Range.Start.Line - 14, error.Hint)

[<Theory>]
[<InlineData("half n =\n    n // 2", "half : Int -> Int")>]
[<InlineData("same a =\n    a", "same : a -> a")>]
[<InlineData("twice n =\n    n * 2", "twice : number -> number")>]
[<InlineData("red =\n    S.Red", "red : Colour")>]
[<InlineData("line =\n    S.Line 1", "line : S.Line")>]
[<InlineData("found =\n    Dict.fromList [ ( 1, \"a\" ) ]", "found : Dict.Dict number String")>]
[<InlineData("load name =\n    Files.read name", "load : String -> Task.Task String String")>]
[<InlineData("sizes line =\n    [ line.count + 1 ]", "sizes : { r | count : number } -> List number")>]
let ``a definition without a signature is told with the line to add`` (body: string, line: string) =
    Assert.Equal<(string * int * string) list>([ "L001", 1, $"Add this line above it: {line}" ], said asked body)

/// The fields may fit by chance, and the name would say that the rule holds.
[<Fact>]
let ``a record with the fields of a type that has a rule is not given its name`` () =
    let ruled =
        moduleOf (
            lines [
                "module Main exposing (main)"
                "type alias Line ="
                "    invariant { count } -> count >= 1"
                "    { count : Int }"
                "main : Int"
                "main ="
                "    1"
                "empty count ="
                "    { count = count // 2 }"
            ]
        )

    let hints = errorsWith asked [ ruled ] |> List.map (fun error -> error.Code, error.Hint)
    Assert.Equal<(string * string) list>([ "L001", "Add this line above it: empty : Int -> { count : Int }" ], hints)

[<Fact>]
let ``nothing is asked where a signature stands, inside a let, or without the setting`` () =
    Assert.Empty(said asked "half : Int -> Int\nhalf n =\n    let\n        two =\n            2\n    in\n    n // two")
    Assert.Empty(said { asked with Unwritten = DotElm.Cli.Settings.Unwritten.NotAsked } "half n =\n    n // 2")

/// The module exposes `open` and `main`, and `load` is its own.
let private effects exposed =
    errorsWith asked [
        files
        moduleOf (
            lines [
                $"module Copy exposing ({exposed})"
                "import Files"
                "import Task exposing (Task)"
                "load : String -> Task String String"
                "load name ="
                "    Files.read name"
                "twice : String -> Task String String"
                "twice name ="
                "    load name |> Task.andThen load"
            ]
        )
    ]
    |> List.map (fun error -> error.Code, error.Range.Start.Line, error.Found, error.Hint)

[<Fact>]
let ``what a module exposes lists its effects, and what it keeps to itself does not`` () =
    let hint = "Add this line below its =: needs Files"
    Assert.Equal<(string * int * string * string) list>([ "L002", 8, "twice uses load", hint ], effects "twice")
    Assert.Equal<(string * int * string * string) list>(
        [ "L002", 5, "load uses Files.read", hint; "L002", 8, "twice uses load", hint ],
        effects ".."
    )

[<Fact>]
let ``an error in the types comes first`` () =
    Assert.Equal<string list>([ "T001" ], said asked "half n =\n    n // \"2\"" |> List.map (fun (code, _, _) -> code))
