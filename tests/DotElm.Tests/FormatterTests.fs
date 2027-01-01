module DotElm.Tests.FormatterTests

open System
open System.IO
open System.Text
open System.Text.Json
open System.Text.RegularExpressions
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

[<Fact>]
let ``formatting moves condition comments and adds type separation`` () =
    let input =
        "module Account exposing (Account, keep)\ntype Account = Account Int\n--@ invariant (Account number) -> number >= 0\nkeep number =\n--@     requires number > 0\n--@     ensures result == number\n    number\n"
    let outcome = Format.formatText input |> Host.get
    Assert.Equal(None, outcome.Problem)
    Assert.Contains("    --@     requires number > 0", outcome.Text)
    Assert.Contains("\n\n--@ invariant", outcome.Text)

[<Fact>]
let ``formatting lays out a condition like other Elm`` () =
    let input =
        "module Account exposing (Account, keep)\ntype Account =\n    invariant (Account number) -> number>=0\n    \
         | Account Int\nkeep number =\n  requires\n    number>0\n  ensures result==number\n  number\n"
    let outcome = Format.formatText input |> Host.get
    Assert.Equal(None, outcome.Problem)
    Assert.Equal(None, outcome.Left)
    Assert.Contains(
        "keep number =\n    requires\n        number > 0\n    ensures result == number\n    number",
        outcome.Text
    )
    Assert.Equal(outcome.Text, (Format.formatText outcome.Text |> Host.get).Text)

[<Fact>]
let ``condition formatting permits the same exposing sort as ordinary Elm`` () =
    let input =
        "module Account exposing (keep, Account)\ntype Account =\n    invariant _ -> True\n    | Account Int\n\
         keep number =\n    ensures result == number\n    number\n"
    let outcome = Format.formatText input |> Host.get
    Assert.Equal(None, outcome.Left)
    Assert.Equal(None, outcome.Problem)
    Assert.StartsWith("module Account exposing (Account, keep)", outcome.Text)
    Assert.Equal(outcome.Text, (Format.formatText outcome.Text |> Host.get).Text)

/// Each rule on its own line below the `=`. A `|` before the first case stays when it was written, and only then.
[<Theory>]
[<InlineData("type T =\n\n  invariant (T number)->number > 0\n"
             + "  invariant (T number) ->\n        number < 10\n  | T Int | None",
             "type T =\n    invariant (T number) -> number > 0\n"
             + "    invariant (T number) ->\n        number < 10\n    | T Int\n    | None\n")>]
[<InlineData("type alias T = invariant { count }->count > 0\n               { count : Int }",
             "type alias T =\n    invariant { count } -> count > 0\n    { count : Int }\n")>]
[<InlineData("type alias T =\n  -- Never empty.\n  invariant count -> count > 0\n  -- Of boxes.\n  Int",
             "type alias T =\n    -- Never empty.\n    invariant count -> count > 0\n    -- Of boxes.\n    Int\n")>]
[<InlineData("type T =\n  -- Never less.\n  invariant (T number) -> number > 0\n  -- The only case.\n  | T Int",
             "type T =\n    -- Never less.\n    invariant (T number) -> number > 0\n"
             + "    -- The only case.\n    | T Int\n")>]
[<InlineData("type alias T = deriving Json,Form\n    invariant { count }->count > 0\n  { count : Int }",
             "type alias T =\n    deriving Json, Form\n    invariant { count } -> count > 0\n    { count : Int }\n")>]
[<InlineData("type T =\n  -- To send it.\n  deriving Json\n  | A | B Int",
             "type T =\n    -- To send it.\n    deriving Json\n    | A\n    | B Int\n")>]
[<InlineData("type T = | A | B Int", "type T =\n    | A\n    | B Int\n")>]
[<InlineData("type T\n    = | A\n    -- Why B.\n    | B -- The last.",
             "type T =\n    | A\n    -- Why B.\n    | B -- The last.\n")>]
[<InlineData("type T = -- | no case\n    A | B", "type T\n    = -- | no case\n      A\n    | B\n")>]
[<InlineData("type T = A | B Int", "type T\n    = A\n    | B Int\n")>]
let ``a type keeps its rules and its first bar`` (written: string) (expected: string) =
    let outcome = Format.formatText ("module Main exposing (T)\n\n" + written + "\n\n\none = 1\n") |> Host.get
    Assert.Equal(None, outcome.Problem)
    Assert.Equal(None, outcome.Left)
    Assert.Equal("module Main exposing (T)\n\n\n" + expected + "\n\none =\n    1\n", outcome.Text)
    Assert.Equal(outcome.Text, (Format.formatText outcome.Text |> Host.get).Text)

[<Fact>]
let ``formatting an invariant keeps the following definition's documentation attached`` () =
    let input =
        "module Account exposing (Account, make)\ntype Account =\n    \
         invariant (Account number) -> number >= 0\n    | Account Int\n\n{-| Make an account. -}\n\
         make : Int -> Account\nmake number =\n    requires number >= 0\n    Account number\n"
    let outcome = Format.formatText input |> Host.get
    Assert.Equal(None, outcome.Problem)
    Assert.Equal(None, outcome.Left)
    Assert.Contains("{-| Make an account.\n-}\nmake : Int -> Account", outcome.Text)
    Assert.True(
        outcome.Text.IndexOf("invariant", StringComparison.Ordinal) < outcome.Text.IndexOf(
            "{-| Make",
            StringComparison.Ordinal
        )
    )
    Assert.Equal(outcome.Text, (Format.formatText outcome.Text |> Host.get).Text)

[<Fact>]
let ``comment conversion is exactly reversible and leaves standard Elm`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm-conditions-convert-")
    let path = Path.Combine(folder.FullName, "Account.elm")
    let input =
        String.concat "\r\n" [
            "module Account exposing (Account, keep)"
            "type Account ="
            "    invariant (Account number) -> number >= 0"
            "    | Account Int"
            "type Kind = | First | Second"
            "keep number ="
            "    requires"
            "        number > 0"
            "    returns same"
            "    let"
            "        half ="
            "            number // 2"
            ""
            "        rest = number - half"
            "    ensures same == half + rest"
            "    number"
            ""
        ]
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
    let outcome = Format.formatText text |> Host.get
    match outcome.Problem with
    | Some problem -> failwith problem
    | None ->
        match outcome.Left with
        | Some _ -> Assert.Equal(text, outcome.Text)
        | None ->
            Assert.Equal(commentCount text, commentCount outcome.Text)
            let again = Format.formatText outcome.Text |> Host.get
            Assert.Equal(None, again.Problem)
            Assert.Equal(outcome.Text, again.Text)

/// What the formatter's answer depends on, besides the text.
let private means () = [
    File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, __SOURCE_FILE__))
    yield! SeenBefore.compilerParts [ "Formatted"; "Commented"; "Layout"; "Box" ]
]

let private allSafe name (files: string seq) =
    let texts = [ for file in files -> File.ReadAllText file ]
    SeenBefore.withNew name (means ()) texts id (List.iter assertSafe)

let private elm (lines: string list) = String.concat "\n" lines

[<Fact>]
let ``formatText writes the standard layout`` () =
    let outcome = Format.formatText (elm [ "module A exposing (x)"; ""; "x=1" ]) |> Host.get
    Assert.Equal(None, outcome.Left)
    Assert.Equal(None, outcome.Problem)
    Assert.Equal("module A exposing (x)\n\n\nx =\n    1\n", outcome.Text)

[<Fact>]
let ``formatting closes an empty record pattern without a space`` () =
    let outcome = Format.formatText "module A exposing (count)\n\ncount { } = 4\n" |> Host.get
    Assert.Equal(None, outcome.Left)
    Assert.Equal(None, outcome.Problem)
    Assert.Equal("module A exposing (count)\n\n\ncount {} =\n    4\n", outcome.Text)

[<Fact>]
let ``formatting never changes a number`` () =
    let outcome =
        elm [ "module A exposing (x)"; ""; "x=[ 123456789012345680000, 1.5, 0x1f ]" ] |> Format.formatText |> Host.get
    Assert.Equal(None, outcome.Left)
    Assert.Contains("[ 123456789012345680000, 1.5, 0x1F ]", outcome.Text)

/// The file has untidy programs with the layout that elm-format 0.8.8 gives them.
[<Fact>]
let ``ordinary Elm gets the layout of elm-format`` () =
    let cases =
        File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/layouts.jsonl"))
        |> Seq.map (fun line -> JsonDocument.Parse(line).RootElement)
        |> Seq.map (fun case ->
            let text (name: string) = case.GetProperty(name).GetString()
            text "name", text "untidy", text "tidy")
        |> List.ofSeq
    Assert.True(cases.Length > 20)
    for name, untidy, tidy in cases do
        for given in [ untidy; tidy ] do
            let outcome = Format.formatText given |> Host.get
            Assert.Equal(name + "\n" + tidy, name + "\n" + (outcome.Problem |> Option.defaultValue outcome.Text))
            Assert.Equal(None, outcome.Left)

let private laidOut (untidy: string list) (tidy: string list) =
    let expected = elm (tidy @ [ "" ])
    for given in [ elm untidy; expected ] do
        let outcome = Format.formatText given |> Host.get
        Assert.Equal(None, outcome.Problem)
        Assert.Equal(None, outcome.Left)
        Assert.Equal(expected, outcome.Text)

[<Fact>]
let ``a declaration keeps its .NET binding and claim on separate lines`` () =
    laidOut [
        "module A exposing (root, make, length)"
        "import  dotnet  System.Math  as  Math"
        "root : Float -> Float"
        "root ="
        "  pure"
        "  dotnet  Math.Sqrt"
        "make = dotnet new System.Object"
        "length = dotnet  System.String.Length"
        "escape ="
        "  pure   \"It reads a \\\"table\\\"\""
        "  dotnet  System.Uri.EscapeDataString"
    ] [
        "module A exposing (length, make, root)"
        ""
        "import dotnet System.Math as Math"
        ""
        ""
        "root : Float -> Float"
        "root ="
        "    pure"
        "    dotnet Math.Sqrt"
        ""
        ""
        "make ="
        "    dotnet new System.Object"
        ""
        ""
        "length ="
        "    dotnet System.String.Length"
        ""
        ""
        "escape ="
        "    pure \"It reads a \\\"table\\\"\""
        "    dotnet System.Uri.EscapeDataString"
    ]

[<Fact>]
let ``the steps of a do stand under each other`` () =
    laidOut [
        "module A exposing (main)"
        "main ="
        "  do"
        "      text<-read   \"a\""
        "      -- what is written"
        "      let"
        "        size=String.length text"
        "      ( first,second ) <- both"
        "                             text size"
        "      write first"
        "      Task.succeed(size)"
    ] [
        "module A exposing (main)"
        ""
        ""
        "main ="
        "    do"
        "        text <- read \"a\""
        "        -- what is written"
        "        let"
        "            size ="
        "                String.length text"
        "        ( first, second ) <-"
        "            both"
        "                text"
        "                size"
        "        write first"
        "        Task.succeed size"
    ]

[<Fact>]
let ``holes, texts with values and needs have a layout`` () =
    laidOut [
        "module A exposing (f)"
        "f name="
        "  needs FileSystem,Terminal"
        "  requires name/=\"\""
        "  say $\"Hello {name}: {_}\"  _"
    ] [
        "module A exposing (f)"
        ""
        ""
        "f name ="
        "    needs FileSystem, Terminal"
        "    requires name /= \"\""
        "    say $\"Hello {name}: {_}\" _"
    ]

[<Fact>]
let ``the names for the rules have a layout`` () =
    laidOut [
        "module A exposing (f)"
        "f name="
        "  returns (next,outputs)"
        "  let isLow=name==\"\""
        "      -- what is empty"
        "      { first }=outputs"
        "  ensures isLow||first==next"
        "  let x=1"
        "  in (x,name)"
    ] [
        "module A exposing (f)"
        ""
        ""
        "f name ="
        "    returns ( next, outputs )"
        "    let"
        "        isLow ="
        "            name == \"\""
        ""
        "        -- what is empty"
        "        { first } ="
        "            outputs"
        "    ensures isLow || first == next"
        "    let"
        "        x ="
        "            1"
        "    in"
        "    ( x, name )"
    ]

[<Fact>]
let ``a foreign module has the same layout as others`` () =
    laidOut [ "foreign module M exposing (T,f)"; "type T"; "f:T->Int"; "{-| g -}"; "g : Int"; "g=pure" ] [
        "foreign module M exposing (T, f)"
        ""
        ""
        "type T"
        ""
        ""
        "f : T -> Int"
        ""
        ""
        "{-| g"
        "-}"
        "g : Int"
        "g ="
        "    pure"
    ]

[<Fact>]
let ``a file whose comment would be lost stays as it is`` () =
    let text = elm [ "module A exposing (x)"; ""; "x a {- c -} b=1" ]
    let outcome = Format.formatText text |> Host.get
    Assert.Equal(text, outcome.Text)
    Assert.Equal(Some "a comment is at a place where it would be lost", outcome.Left)

[<Fact>]
let ``formatText reports the compiler's error and leaves text that does not parse`` () =
    let text = elm [ "module A exposing (x)"; ""; "x =" ]
    let outcome = Format.formatText text |> Host.get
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
