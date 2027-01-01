/// `needs`: the effects that a definition can have, by name, checked against what it mentions.
module DotElm.Tests.NeedsTests

open DotElm.Tests.Libraries
open Xunit

let private lines = String.concat "\n"

let private files =
    moduleOf (
        lines [
            "foreign module Files exposing (label, read, write)"
            "import Task exposing (Task)"
            "read : String -> Task String String"
            "write : String -> String -> Task String ()"
            "label : String -> String"
            "label = pure"
        ]
    )

let private raw =
    moduleOf (
        lines [
            "foreign module Screen.Raw exposing (say)"
            "import Task exposing (Task)"
            "say : String -> Task String ()"
        ]
    )

let private screen =
    moduleOf "module Screen exposing (..)\n\nimport Screen.Raw\n\nsay = Screen.Raw.say\n\nblank = \"\"\n"

let private imports = "import Files\nimport Screen\nimport Task exposing (Task)\nimport Time"

/// The errors of a module that can use both libraries, by code, line, what was found and the advice.
let private said body =
    let main = moduleOf $"module Main exposing (..)\n\n{imports}\n\n\n{body}\n"
    errorsWith { own with IsLibrary = true } [ files; raw; screen; main ]
    |> List.map (fun error -> error.Code, error.Range.Start.Line - 8, error.Found, error.Hint)

let private right body = Assert.Equal<(string * int * string * string) list>([], said body)

[<Theory>]
[<InlineData("copy from to =\n    needs Files\n    Files.read from |> Task.andThen (Files.write to)")>]
[<InlineData("copy from =\n    needs Files, Screen\n    do\n        text <- Files.read from\n        Screen.say text")>]
[<InlineData("copy from =\n    needs Files\n    needs Screen\n    Files.read from |> Task.andThen Screen.say")>]
[<InlineData("copy from =\n    needs\n        Files,\n        Screen\n    Files.read from |> Task.andThen Screen.say")>]
[<InlineData("both =\n    needs Files\n    [ Files.read \"a\", Files.read \"b\" ] |> Task.sequence")>]
[<InlineData("kept =\n    needs Files\n    { load = Files.read, count = 1 }")>]
[<InlineData("now =\n    needs Time\n    Time.now |> Task.map Time.posixToMillis")>]
[<InlineData("half n =\n    needs Files\n    requires n > 0\n    let a = Files.read \"a\" in a")>]
let ``a definition that lists what it can do is right`` (body: string) = right body

[<Theory>]
[<InlineData("f = Files.label Screen.blank")>]
[<InlineData("f : Task x a -> Task x ( a, Int )\nf step = step |> Task.map (\\a -> ( a, 1 ))")>]
[<InlineData("f = Files.read \"a\"")>]
[<InlineData("needs a b = a\n\ntype Water = Water\n\nf =\n    needs Water 1")>]
[<InlineData("needs a = a\n\nf =\n    needs\n        1")>]
let ``without a list nothing is asked`` (body: string) = right body

[<Fact>]
let ``what is missing says through which name it is reached`` () =
    let body = "load name = Files.read name\n\nshow name =\n    needs Screen\n    load name |> Task.andThen Screen.say"
    Assert.Equal<(string * int * string * string) list>(
        [ "E001", 4, "show uses load", "Add Files to this line, or do without load." ],
        said body
    )
    Assert.Equal<(string * int * string * string) list>(
        [ "E001", 2, "f uses Screen.say", "Add Screen to this line, or do without Screen.say." ],
        said "f a =\n    needs Files\n    Files.read a |> Task.andThen Screen.say"
    )

[<Fact>]
let ``definitions that call each other need the same`` () =
    let body =
        "ping n =\n    needs Files\n    if n == 0 then Files.write \"a\" \"b\" else pong (n - 1)\n\n"
        + "pong n =\n    needs Screen\n    if n == 0 then Screen.say \"b\" else ping (n - 1)"
    Assert.Equal<(string * int * string) list>(
        [ "E001", 2, "ping uses Screen.say"; "E001", 6, "pong uses Files.write" ],
        said body |> List.map (fun (code, line, found, _) -> code, line, found)
    )

[<Theory>]
[<InlineData("f =\n    needs Files\n    1", "Files", "f has no effects. Remove this line.")>]
[<InlineData("f =\n    needs Files, Screen\n    Files.read \"a\"", "Screen", "f needs Files. Remove Screen.")>]
[<InlineData("f =\n    needs Files, Filez\n    Files.read \"a\"", "Filez", "f needs Files. Remove Filez.")>]
let ``what is listed and not needed is refused`` (body: string, found: string, hint: string) =
    Assert.Equal<(string * int * string * string) list>([ "E002", 2, found, hint ], said body)

[<Theory>]
[<InlineData("f =\n    let\n        g =\n            needs Files\n            1\n    in\n    g", "P001")>]
[<InlineData("f =\n    needs Files", "R017")>]
let ``needs stands before the body of a definition at the top`` (body: string, code: string) =
    Assert.Contains(code, said body |> List.map (fun (code, _, _, _) -> code))
