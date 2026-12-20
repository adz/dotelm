module Termacy.Elm.Tests.ParserErrorTests

open Xunit
open Termacy.Elm.Compiler

let brokenPrograms () =
    [
        "x =\n1", 3, 1, "indented continuation", "'1'", "Indent this line beyond its enclosing declaration."
        " x = 1",
        2,
        2,
        "declaration in column 1",
        "'x'",
        "Align top-level declarations at column 1; indent continuation lines."
        "x = (1", 2, 7, ")", "end of input", "Insert ) here."
        "x = [1", 2, 7, "]", "end of input", "Insert ] here."
        "x = { a = 1", 2, 12, "}", "end of input", "Insert } here."
        "x = (1]", 2, 7, ")", "']'", "Insert ) here."
        "x = \"abc", 2, 5, "\"", "end of input", "Close the literal."
        "x = \"abc\n", 2, 5, "\"", "'\n'", "Close the literal before the newline."
        "x = 'a", 2, 5, "'", "end of input", "Close the literal."
        "x = 'ab'", 2, 5, "one Unicode character", "end of input", "Put exactly one character in single quotes."
        "x = if True then 1", 2, 19, "else", "end of input", "Insert else here."
        "x = if True 1 else 2", 2, 15, "then", "'else'", "Insert then here."
        "x = if a = b then 1 else 2",
        2,
        10,
        "operator such as ==",
        "'='",
        "Use == for equality; = only introduces a definition."
        "x =\t1", 2, 4, "spaces", "'\t'", "Replace the tab with spaces."
        "x = \\a a", 2, 9, "->", "end of input", "Insert -> here."
        "x = case a of\n    A 1", 3, 8, "->", "end of input", "Insert -> here."
        "x 1", 2, 4, "=", "end of input", "Insert = here."
        "x :", 2, 4, "type", "end of input", "Use a type name, tuple or record type."
        "type alias A a", 2, 15, "=", "end of input", "Insert = here."
        "type A = a", 2, 10, "uppercase name", "'a'", "Use an Elm identifier with the expected casing."
        "x = { a : 1 }", 2, 9, "=", "':'", "Insert = here."
        "type alias A = { a Int }", 2, 20, ":", "'Int'", "Insert : here."
        "x = \\ -> 1", 2, 7, "pattern", "'->'", "Use a name, literal, constructor, tuple, list or record pattern."
        "x = [1,]", 2, 8, "expression", "']'", "Add an expression indented beyond its declaration."
        "import example", 2, 8, "module name", "'example'", "Use an uppercase module name."
        "x = \"\\q\"", 2, 6, "valid escape", "'q'", "Use a standard Elm escape such as \\n or \\u{0000}."
        "x = 0x", 2, 5, "hexadecimal digit", "end of input", "Add digits after 0x."
        "x = 1\n{- open", 3, 1, "-}", "end of input", "Close the block comment."
        "x = @", 2, 5, "Elm token", "'@'", "Remove the unexpected character."
        "x = let\nx = 1\nin x",
        3,
        1,
        "indented let declaration",
        "'x'",
        "Indent declarations beyond the enclosing definition."
        "x = case a of\nA -> 1", 3, 1, "indented case branch", "'A'", "Indent branches beyond the enclosing definition."
        "f 1.2 = 0", 2, 3, "integer pattern", "'1.2'", "Only integer numbers are allowed in patterns."
        "f n =\n    requires n >\n    n",
        4,
        5,
        "indented continuation",
        "'n'",
        "Indent this line beyond its enclosing declaration."
    ]
    |> List.map (fun (source, line, column, expected, found, hint) -> [|
        box source
        box line
        box column
        box expected
        box found
        box hint
    |])

[<Theory>]
[<MemberData(nameof brokenPrograms)>]
let ``broken programs report exact locations and actionable text`` source line column expected found hint =
    match Parser.parseModule ("module Example exposing (..)\n" + source) with
    | Ok _ -> failwith $"Accepted broken program: {source}"
    | Error errors ->
        let error = Assert.Single errors
        Assert.Equal(line, error.Range.Start.Line)
        Assert.Equal(column, error.Range.Start.Column)
        Assert.Equal($"{line}:{column}: expected {expected}; found {found}. {hint}", string error)

[<Fact>]
let ``lexical and grammar errors recover without hiding later declarations`` () =
    let source =
        "module Example exposing (..)\ngood = 0\na = \"open\ngoodAgain = 1\nb = (1]\nstillGood = 2\nc =\t3\nlast = 4\n"
    match Parser.parseModule source with
    | Ok _ -> failwith "Expected errors"
    | Error errors ->
        Assert.True(errors |> List.map (fun error -> error.Range.Start.Line) = [ 3; 5; 7 ])
        Assert.True(errors |> List.map (fun error -> error.Range.Start.Column) = [ 5; 7; 4 ])

[<Theory>]
[<InlineData("(", ")")>]
[<InlineData("[", "]")>]
[<InlineData("{ x = ", " }")>]
let ``deep delimiter families cannot overflow the process stack`` opening closing =
    let source =
        "module Example exposing (..)\nx = " + String.replicate 10000 opening + "0" + String.replicate 10000 closing
    match Parser.parseModule source with
    | Error [ error ] -> Assert.Contains("nesting", error.Expected)
    | Error _ -> failwith "Expected one diagnostic"
    | Ok _ -> ()
