module DotElm.Tests.FormatterTests

open System
open System.IO
open System.Text
open System.Text.RegularExpressions
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

[<Fact>]
let ``official formatter moves condition comments and adds type separation`` () =
    let input =
        "module Account exposing (Account, keep)\ntype Account = Account Int\n--@ invariant (Account number) -> number >= 0\nkeep number =\n--@     requires number > 0\n--@     ensures result == number\n    number\n"
    let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) input |> Host.get
    Assert.Equal(None, outcome.Problem)
    Assert.Contains("    --@     requires number > 0", outcome.Text)
    Assert.Contains("\n\n--@ invariant", outcome.Text)

[<Fact>]
let ``condition formatting restores multiline conditions at the formatted body column`` () =
    let input =
        "module Account exposing (Account, keep)\ntype Account=Account Int\ninvariant (Account number) -> number>=0\nkeep number =\n  requires\n    number>0\n  ensures result==number\n  number\n"
    let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) input |> Host.get
    Assert.Equal(None, outcome.Problem)
    Assert.Equal(None, outcome.Left)
    Assert.Contains("keep number =\n    requires\n      number>0\n    ensures result==number\n    number", outcome.Text)
    Assert.Equal(
        outcome.Text,
        (Format.formatText ((TestSurroundings.current ()).Formatter) outcome.Text |> Host.get).Text
    )

[<Fact>]
let ``condition formatting permits the same exposing sort as ordinary Elm`` () =
    let input =
        "module Account exposing (keep, Account)\ntype Account = Account Int\ninvariant _ -> True\nkeep number =\n    ensures result == number\n    number\n"
    let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) input |> Host.get
    Assert.Equal(None, outcome.Left)
    Assert.Equal(None, outcome.Problem)
    Assert.StartsWith("module Account exposing (Account, keep)", outcome.Text)
    Assert.Equal(
        outcome.Text,
        (Format.formatText ((TestSurroundings.current ()).Formatter) outcome.Text |> Host.get).Text
    )

[<Theory>]
[<InlineData("invariant (T number) -> number > 0\n")>]
[<InlineData("invariant (T number) ->\n    number > 0\n")>]
[<InlineData("invariant (T number) -> number > 0\ninvariant (T number) ->\n    number < 10\n")>]
let ``formatting attaches invariants directly to their type`` invariant =
    for separation in [ "\n"; "\n\n\n" ] do
        let input = "module Main exposing (T)\n\ntype T\n    = T Int" + separation + invariant
        let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) input |> Host.get
        Assert.Equal(None, outcome.Problem)
        Assert.Equal(None, outcome.Left)
        Assert.Contains("    = T Int\ninvariant", outcome.Text)
        Assert.DoesNotContain("\n\ninvariant", outcome.Text)
        Assert.Equal(
            outcome.Text,
            (Format.formatText ((TestSurroundings.current ()).Formatter) outcome.Text |> Host.get).Text
        )

[<Fact>]
let ``formatting an invariant keeps the following definition's documentation attached`` () =
    let input =
        "module Account exposing (Account, make)\ntype Account=Account Int\ninvariant (Account number) -> number >= 0\n\n{-| Make an account. -}\nmake : Int -> Account\nmake number =\n    requires number >= 0\n    Account number\n"
    let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) input |> Host.get
    Assert.Equal(None, outcome.Problem)
    Assert.Equal(None, outcome.Left)
    Assert.Contains("{-| Make an account.\n-}\nmake : Int -> Account", outcome.Text)
    Assert.True(
        outcome.Text.IndexOf("invariant", StringComparison.Ordinal) < outcome.Text.IndexOf(
            "{-| Make",
            StringComparison.Ordinal
        )
    )
    Assert.Equal(
        outcome.Text,
        (Format.formatText ((TestSurroundings.current ()).Formatter) outcome.Text |> Host.get).Text
    )

[<Fact>]
let ``comment conversion is exactly reversible and leaves standard Elm`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm-conditions-convert-")
    let path = Path.Combine(folder.FullName, "Account.elm")
    let input =
        "module Account exposing (Account, keep)\r\ntype Account = Account Int\r\ninvariant (Account number) -> number >= 0\r\nkeep number =\r\n    requires\r\n        number > 0\r\n    ensures result == number\r\n    number\r\n"
    try
        File.WriteAllText(path, input)
        Assert.Equal(0, Program.main [| "convert"; "--to-comments"; path |])
        let converted = File.ReadAllText path
        Assert.Contains("--@     requires\r\n--@         number > 0", converted)
        Assert.Empty(errorsOf [ source "Account" converted ] |> List.filter (fun error -> error.Code = "P001"))
        Assert.Equal(0, Program.main [| "convert"; "--from-comments"; path |])
        Assert.Equal(input, File.ReadAllText path)
    finally
        Directory.Delete(folder.FullName, true)

let private commentCount (text: string) = Regex.Matches(text, Regex.Escape "{- c -}").Count

/// Formatting must keep what the code means, its comments, and which definition each doc comment
/// belongs to; a second run must change nothing. The meaning check is done by the formatter itself.
let private assertSafe text =
    let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) text |> Host.get
    match outcome.Problem with
    | Some problem -> failwith problem
    | None ->
        match outcome.Left with
        | Some _ -> Assert.Equal(text, outcome.Text)
        | None ->
            Assert.Equal(commentCount text, commentCount outcome.Text)
            let again = Format.formatText ((TestSurroundings.current ()).Formatter) outcome.Text |> Host.get
            Assert.Equal(None, again.Problem)
            Assert.Equal(outcome.Text, again.Text)

/// What the formatter's answer depends on, besides the text.
let private means () =
    let formatter = (TestSurroundings.current ()).Formatter |> Option.defaultValue ""
    let program = if File.Exists formatter then Convert.ToHexString(File.ReadAllBytes formatter) else formatter
    [
        program
        File.ReadAllText(Path.Combine(root, "src/DotElm.Cli/Format.fs"))
        File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, __SOURCE_FILE__))
        yield! SeenBefore.compilerParts [ "Formatted"; "Commented" ]
    ]

let private allSafe name (files: string seq) =
    let texts = [ for file in files -> File.ReadAllText file ]
    SeenBefore.withNew name (means ()) texts id (List.iter assertSafe)

let private elm (lines: string list) = String.concat "\n" lines

[<Fact>]
let ``formatText writes the standard layout`` () =
    let outcome =
        Format.formatText ((TestSurroundings.current ()).Formatter) (elm [ "module A exposing (x)"; ""; "x=1" ])
        |> Host.get
    Assert.Equal(None, outcome.Left)
    Assert.Equal(None, outcome.Problem)
    Assert.Equal("module A exposing (x)\n\n\nx =\n    1\n", outcome.Text)

/// elm-format has no place for such a number, and writes -5670419503621181312 for this one.
[<Fact>]
let ``formatting never changes a number`` () =
    let text = elm [ "module A exposing (x)"; ""; "x=[ 123456789012345680000, 1.5 ]" ]
    let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) text |> Host.get
    Assert.Equal(text, outcome.Text)
    Assert.Equal(Some "elm-format would change what it means; original left unchanged", outcome.Left)

[<Fact>]
let ``formatText leaves a foreign module unchanged`` () =
    let text = elm [ "foreign module M exposing (f)"; ""; "type T"; ""; "f : T" ]
    let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) text |> Host.get
    Assert.Equal(Some "foreign module", outcome.Left)
    Assert.Equal(text, outcome.Text)

[<Fact>]
let ``formatText reports the compiler's error and leaves text that does not parse`` () =
    let text = elm [ "module A exposing (x)"; ""; "x =" ]
    let outcome = Format.formatText ((TestSurroundings.current ()).Formatter) text |> Host.get
    Assert.Equal(text, outcome.Text)
    Assert.True(outcome.Problem.IsSome)
    Assert.Contains("expected", outcome.Problem.Value)

[<Fact>]
let ``formatting every repo Elm file keeps its tree and comments and is idempotent`` () =
    let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))
    let files =
        [
            for folder in [ "vendor"; "examples"; "tests" ] do
                let path = Path.Combine(root, folder)
                if Directory.Exists path then
                    let separator = string Path.DirectorySeparatorChar
                    yield!
                        Directory.GetFiles(path, "*.elm", SearchOption.AllDirectories)
                        |> Array.filter (fun file ->
                            not (
                                file.Contains(separator + "bin" + separator)
                                || file.Contains(separator + "obj" + separator)
                            ))
        ]
        |> List.sort
    Assert.NotEmpty files
    allSafe "formatter-repository" files

[<Fact>]
let ``formatting every corpus case keeps its tree and comments and is idempotent`` () =
    let corpus = Environment.GetEnvironmentVariable "DOTELM_CORPUS"
    Assert.False(String.IsNullOrEmpty corpus, "DOTELM_CORPUS is not set")
    let root = Path.Combine(corpus, "cases")
    Assert.True(Directory.Exists root, "DOTELM_CORPUS names a folder without cases")
    let files =
        Directory.GetFiles(root, "*.elm", SearchOption.AllDirectories)
        |> Array.filter (fun path -> not (path.Contains("held", StringComparison.Ordinal)))
        |> Array.sort
        |> Array.indexed
        |> Array.filter (fun (index, _) -> index % 5 = 0)
        |> Array.map snd
    Assert.NotEmpty files
    allSafe "formatter-corpus" files

let private basePrograms = [
    elm [ "module Basic exposing (value)"; ""; "import List"; ""; "value : Int"; "value ="; "    List.sum [ 1, 2, 3 ]" ]
    elm [
        "module Color exposing (Color, describe)"
        ""
        "type Color"
        "    = Red"
        "    | Green"
        "    | Blue"
        ""
        "describe : Color -> String"
        "describe color ="
        "    case color of"
        "        Red ->"
        "            \"red\""
        ""
        "        Green ->"
        "            \"green\""
        ""
        "        Blue ->"
        "            \"blue\""
    ]
    elm [
        "module Point exposing (move)"
        ""
        "type alias Point ="
        "    { x : Int, y : Int }"
        ""
        "move : Int -> Point -> Point"
        "move dx point ="
        "    { point | x = point.x + dx }"
        "        |> (\\p -> { p | y = p.y + 1 })"
    ]
    elm [
        "module Pair exposing (sum)"
        ""
        "sum : ( Int, Int ) -> Int"
        "sum pair ="
        "    let"
        "        ( a, b ) ="
        "            pair"
        "    in"
        "    a + b"
    ]
    elm [
        "module Math exposing (area)"
        ""
        "area : Int -> Int -> Int"
        "area width height ="
        "    width * height + 2 * width + 2 * height"
    ]
    elm [
        "module Length exposing (length)"
        ""
        "length : List a -> Int"
        "length list ="
        "    case list of"
        "        [] ->"
        "            0"
        ""
        "        _ :: rest ->"
        "            1 + length rest"
    ]
    elm [
        "module Access exposing (name)"
        ""
        "type alias Person ="
        "    { name : String, age : Int }"
        ""
        "name : Person -> String"
        "name person ="
        "    if person.age > 0 then"
        "        person.name"
        "    else"
        "        \"\""
    ]
    elm [ "port module Sender exposing (send)"; ""; "port send : String -> Cmd msg" ]
    elm [ "module All exposing (..)"; ""; "value ="; "    1" ]
]

/// Puts one block comment in every gap between tokens and scrambles the layout, while keeping the
/// original line structure so the result still parses.
let private scrambleAndComment (rng: Random) (source: string) =
    let tokens = [|
        for token in GrammarTokens.scan source do
            if token.Kind <> GrammarTokens.Kind.End then token
    |]
    let extra = rng.Next(0, 5)
    let builder = StringBuilder()
    let indent column = builder.Append(String(' ', if column <= 1 then 0 else column - 1 + extra)) |> ignore
    for index in 0 .. tokens.Length - 1 do
        let token = tokens[index]
        if index = 0 then
            indent token.Range.Start.Column
        else
            let previous = tokens[index - 1]
            // A qualified name or field access has no space around its dot, and our grammar
            // allows no comment between the dot and the name after it.
            let touchesDot = previous.Text = "." || token.Text = "."
            if touchesDot then
                ()
            elif token.Range.Start.Line = previous.Range.Start.Line then
                builder.Append(String(' ', rng.Next(1, 5))) |> ignore
            else
                for _ in 1 .. (token.Range.Start.Line - previous.Range.Start.Line) do
                    builder.Append('\n') |> ignore
                indent token.Range.Start.Column
        builder.Append(token.Text) |> ignore
        if index < tokens.Length - 1 then
            // Our grammar forbids a comment between a dot and the name after it, so those gaps stay empty.
            let next = tokens[index + 1]
            if token.Text <> "." && next.Text <> "." then builder.Append(" {- c -}") |> ignore
        else
            builder.Append(" {- c -}") |> ignore
    builder.ToString()

[<Fact>]
let ``comments in every place and scrambled layout keep the tree and comments`` () =
    let rng = Random(0x10F0)
    for baseProgram in basePrograms do
        let scrambled = scrambleAndComment rng baseProgram
        Assert.NotEqual<string>(baseProgram, scrambled)
        assertSafe scrambled
