module DotElm.Tests.ParserRegressionTests

open Xunit
open DotElm.Compiler

let private errors source =
    match Parser.parseModule source with
    | Error errors ->
        Assert.NotEmpty errors
        errors
    | Ok _ -> failwith $"Accepted invalid Elm: {source}"

let private parsed source =
    match Parser.parseModule source with
    | Ok tree -> tree
    | Error errors -> failwith (errors |> List.map string |> String.concat "\n")

/// Elm gives these words a meaning only in some places. Published packages use them as names.
[<Theory>]
[<InlineData("effect")>]
[<InlineData("alias")>]
[<InlineData("infix")>]
let ``a word that is not reserved can name anything`` word =
    let source =
        "module Example exposing (..)\n\n"
        + $"type alias Holder =\n    {{ {word} : Int }}\n\n"
        + $"{word} : Int -> Int\n{word} left =\n    left\n\n"
        + $"other {word} =\n    let\n        inner = {word}\n    in\n    {{ {word} = inner }}\n\n"
        + $"last value =\n    case value of\n        Just {word} -> {word}\n        Nothing -> value.{word}\n"
    let tree = parsed source
    Assert.Equal(5, tree.Declarations.Length)
    let again = tree |> Printer.printModule |> parsed
    Assert.True((SyntaxAssertions.withoutPositions tree = SyntaxAssertions.withoutPositions again))

[<Theory>]
[<InlineData("١")>]
[<InlineData("１")>]
[<InlineData("१")>]
[<InlineData("1١")>]
[<InlineData("1.١")>]
[<InlineData("1e١")>]
[<InlineData("1e+１")>]
let ``non ASCII numeric characters give diagnostics and preserve independent errors`` number =
    let diagnostics = errors ("module A exposing (..)\nx = " + number + "\ny = @\n")
    Assert.True(diagnostics |> List.map (fun error -> error.Range.Start.Line) = [ 2; 3 ])
    Assert.Equal(5, diagnostics.Head.Range.Start.Column)
    Assert.Equal(5, diagnostics[1].Range.Start.Column)

[<Theory>]
[<InlineData("answer = 42\n")>]
[<InlineData("-- header omitted\nimport Other exposing (value)\nanswer = value\n")>]
let ``omitted module header defaults to Main exposing everything`` source =
    let tree = parsed source
    Assert.True(tree.Header.Value.Name.Value = [ "Main" ])
    Assert.Equal(Ordinary, tree.Header.Value.Kind)
    Assert.Equal(ExposeAll, tree.Header.Value.Exposing.Value)
    Assert.Single(tree.Declarations) |> ignore
    Assert.Equal(tree.Header.Range.Start, tree.Header.Range.End)
    Assert.True(
        SyntaxAssertions.withoutPositions tree =
            (tree |> Printer.printModule |> parsed |> SyntaxAssertions.withoutPositions)
    )

[<Theory>]
[<InlineData(". field", 7)>]
[<InlineData(". {- gap -}field", 16)>]
[<InlineData("r. field", 8)>]
[<InlineData("r.{- gap -}field", 16)>]
[<InlineData("A. field", 8)>]
let ``field names must touch their dot even across comments`` expression column =
    let diagnostic = errors ("module A exposing (..)\nx = " + expression) |> Assert.Single
    Assert.Equal(2, diagnostic.Range.Start.Line)
    Assert.Equal(column, diagnostic.Range.Start.Column)
    Assert.Equal("field name immediately after '.'", diagnostic.Expected)

[<Theory>]
[<InlineData("x r = { r | }", 13)>]
[<InlineData("x r = { r | {- empty -} }", 25)>]
[<InlineData("type alias R a = { a | }", 24)>]
let ``record extensions need at least one field`` declaration column =
    let diagnostic = errors ("module A exposing (..)\n" + declaration) |> Assert.Single
    Assert.Equal(2, diagnostic.Range.Start.Line)
    Assert.Equal(column, diagnostic.Range.Start.Column)
    Assert.Equal("record field", diagnostic.Expected)

[<Theory>]
[<InlineData("012")>]
[<InlineData("00")>]
[<InlineData("00.1")>]
[<InlineData("01e2")>]
[<InlineData("-012")>]
[<InlineData("0x１")>]
let ``decimal leading zeroes and non ASCII hexadecimal digits are rejected`` number =
    let diagnostic = errors ("module A exposing (..)\nx = " + number) |> Assert.Single
    Assert.Equal(2, diagnostic.Range.Start.Line)
    Assert.Equal((if number.StartsWith("-") then 6 else 5), diagnostic.Range.Start.Column)

[<Theory>]
[<InlineData("x = if True\nthen 1\n    else 2", 3)>]
[<InlineData("x = if True then 1\nelse 2", 3)>]
[<InlineData("x = case a\nof\n    A -> 1", 3)>]
[<InlineData("x = let\n        a = 1\nin\n    a", 4)>]
[<InlineData("x = \\a\n-> a", 3)>]
[<InlineData("x = case a of\n    A\n-> 1", 4)>]
[<InlineData("x : A\n-> B", 3)>]
[<InlineData("x = [1\n]", 3)>]
[<InlineData("x = (1\n)", 3)>]
[<InlineData("x = { a = 1\n}", 3)>]
[<InlineData("f (Just x\n) = x", 3)>]
[<InlineData("type alias X = (A\n)", 3)>]
[<InlineData("x\n= 1", 3)>]
[<InlineData("x = [1\n,2]", 3)>]
[<InlineData("type X = A\n| B", 3)>]
let ``column one cannot continue a top level declaration`` declaration line =
    let diagnostic = errors ("module A exposing (..)\n" + declaration + "\ny = 2\n") |> Assert.Single
    Assert.Equal(line, diagnostic.Range.Start.Line)
    Assert.Equal(1, diagnostic.Range.Start.Column)
    Assert.Equal("indented continuation", diagnostic.Expected)

[<Fact>]
let ``column one cannot close an exposing list`` () =
    let diagnostic = errors "module A exposing (x\n)\nx = 1\n" |> Assert.Single
    Assert.Equal(2, diagnostic.Range.Start.Line)
    Assert.Equal(1, diagnostic.Range.Start.Column)
    Assert.Equal("indented continuation", diagnostic.Expected)

[<Fact>]
let ``indented continuations remain valid in every grammar family`` () =
    let source =
        "module A exposing\n    (f, x, T(..))\ntype T = A\n    | B\nf : A\n    -> B\nf (Just a\n    )\n    =\n    case a\n    of\n        A\n            ->\n            if True\n            then 1\n            else 2\nx =\n    let\n        a = [1\n            , 2\n            ]\n    in\n    (\\b\n        -> { field = b\n           }\n    ) a\n"
    let tree = parsed source
    Assert.True(
        SyntaxAssertions.withoutPositions tree =
            (tree |> Printer.printModule |> parsed |> SyntaxAssertions.withoutPositions)
    )

[<Theory>]
[<InlineData("3", 1)>]
[<InlineData("@", 2)>]
let ``a misindented binding is recovered with its enclosing let`` last errorsExpected =
    let source = "module A exposing (..)\nx =\n    let\n        a = 1\nb = 2\n    in\n    b\ny = " + last + "\n"
    let diagnostics = errors source
    Assert.Equal(errorsExpected, diagnostics.Length)
    Assert.Equal(5, diagnostics.Head.Range.Start.Line)
    Assert.Equal(1, diagnostics.Head.Range.Start.Column)
    Assert.Equal("in", diagnostics.Head.Expected)
    if errorsExpected = 2 then Assert.Equal(8, diagnostics[1].Range.Start.Line)

[<Fact>]
let ``recovery does not hide later errors when in is genuinely missing`` () =
    let diagnostics =
        errors
            "module A exposing (..)\nx = let\n        a = 1\ny = @\nz = let\n        b = 2\n    in\n    @\nlast = 3\n"
    Assert.True(diagnostics |> List.map (fun error -> error.Range.Start.Line) = [ 4; 4; 8 ])

let private countConditionals (tree: Module) =
    let mutable current =
        match tree.Declarations.Head.Value with
        | ValueDeclaration(_, body) -> body
        | _ -> failwith "Expected a value"
    let mutable count = 0
    let mutable running = true
    while running do
        match current.Value with
        | IfExpression(_, _, tail) ->
            count <- count + 1
            current <- tail
        | _ -> running <- false
    count

[<Fact>]
let ``one thousand else if alternatives are flat for parsing and printing`` () =
    let source =
        "module A exposing (..)\nx n = "
        + ([ for i in 1..1000 -> $"if n == {i} then {i} else " ] |> String.concat "")
        + "0\n"
    let tree = parsed source
    Assert.Equal(1000, countConditionals tree)
    let again = tree |> Printer.printModule |> parsed
    Assert.Equal(1000, countConditionals again)
    Assert.Equal(Printer.printModule tree, Printer.printModule again)

[<Fact>]
let ``printing a constructed thousand alternative tree does not introduce deep nesting`` () =
    let tree = parsed "module A exposing (..)\nx = 0\n"
    let declaration = tree.Declarations.Head
    match declaration.Value with
    | ValueDeclaration(head, seed) ->
        let mutable body = seed
        for _ in 1..1000 do
            body <- { seed with Value = IfExpression(seed, seed, body) }
        let changed = { tree with Declarations = [ { declaration with Value = ValueDeclaration(head, body) } ] }
        Assert.Equal(1000, changed |> Printer.printModule |> parsed |> countConditionals)
    | _ -> failwith "Expected a value"

[<Theory>]
[<InlineData("é")>]
[<InlineData("λ")>]
[<InlineData("𐐨")>]
[<InlineData("x中")>]
[<InlineData("x1_")>]
let ``Unicode cased initials and alphanumeric name tails are recognized by scalar`` (name: string) =
    let tree = parsed ($"module A exposing (..)\n{name} = 1\nx = {name}\n")
    match tree.Declarations.Head.Value with
    | ValueDeclaration(Named(identifier, []), _) ->
        Assert.Equal(name, identifier.Value)
        Assert.Equal(1 + System.Linq.Enumerable.Count(name.EnumerateRunes()), identifier.Range.End.Column)
    | _ -> failwith "Expected a Unicode name"
    Assert.True(
        SyntaxAssertions.withoutPositions tree =
            (tree |> Printer.printModule |> parsed |> SyntaxAssertions.withoutPositions)
    )

[<Theory>]
[<InlineData("中")>]
[<InlineData("á")>]
[<InlineData("١a")>]
[<InlineData("𝟙")>]
[<InlineData("x⁺")>]
[<InlineData("x→y")>]
[<InlineData("x≤y")>]
[<InlineData("x−y")>]
[<InlineData("x×y")>]
[<InlineData("x÷y")>]
let ``Unicode categories do not widen Elm initials digits or operators`` expression =
    errors ("module A exposing (..)\nx = " + expression) |> Assert.Single |> ignore

[<Theory>]
[<InlineData(0xD800)>]
[<InlineData(0xDC00)>]
let ``isolated UTF16 surrogates give errors rather than Rune exceptions`` code =
    for delimiters in [ "'"; "\"" ] do
        let diagnostic =
            errors ("module A exposing (..)\nx = " + delimiters + string (char code) + delimiters) |> Assert.Single
        Assert.Equal(2, diagnostic.Range.Start.Line)
        Assert.Equal(6, diagnostic.Range.Start.Column)
        Assert.Equal("Unicode scalar value", diagnostic.Expected)

[<Fact>]
let ``null input gives a diagnostic rather than a null reference exception`` () =
    let diagnostic = errors null |> Assert.Single
    Assert.Equal("source text", diagnostic.Expected)

[<Theory>]
[<InlineData("module\nA exposing (..)\nx = 1", 2)>]
[<InlineData("module A exposing (..)\nimport\nOther\nx = 1", 3)>]
[<InlineData("module A exposing (..)\nimport Other as\nAlias\nx = 1", 3)>]
[<InlineData("module A exposing (..)\ntype\nA = A", 3)>]
[<InlineData("module A exposing (..)\ntype alias\nA = Int", 3)>]
[<InlineData("module A exposing (..)\ntype A\narg = A", 3)>]
[<InlineData("module A exposing (..)\nport\nsend : Int", 3)>]
[<InlineData("module A exposing (..)\ninfix\nleft 1 (+) = f", 3)>]
[<InlineData("module A exposing (..)\ninfix left\n1 (+) = f", 3)>]
[<InlineData("module A exposing (..)\nf {\nfield\n    } = field", 3)>]
[<InlineData("module A exposing (..)\nf (\nx\n    ) = x", 3)>]
[<InlineData("module A exposing (..)\nf (x as\nall\n    ) = all", 3)>]
[<InlineData("module A exposing (..)\nf (x ::\nxs\n    ) = x", 3)>]
let ``names within declarations and patterns cannot continue at column one`` source line =
    let diagnostic = errors source |> Assert.Single
    Assert.Equal(line, diagnostic.Range.Start.Line)
    Assert.Equal(1, diagnostic.Range.Start.Column)
    Assert.Equal("indented continuation", diagnostic.Expected)

[<Fact>]
let ``space before a dot can introduce an accessor argument`` () =
    let tree =
        parsed "module A exposing (..)\nx = map .field [{ field = 1 }]\ny r = r.field\nz = [0, 0.1, 0e3, 0x00FF]\n"
    match tree.Declarations.Head.Value with
    | ValueDeclaration(_, { Value = Application(_, [ { Value = Accessor _ }; { Value = ListExpression [ _ ] } ]) }) ->
        ()
    | _ -> failwith "Expected application to an accessor"
    Assert.True(
        SyntaxAssertions.withoutPositions tree =
            (tree |> Printer.printModule |> parsed |> SyntaxAssertions.withoutPositions)
    )

[<Theory>]
[<InlineData("f x =\n    case x of\n        -1 -> 1\n        _ -> 0",
             "4:9: expected pattern; found '-'. A pattern cannot be a negative number. Compare with == instead.")>]
[<InlineData("f = let\n    x = 1\n    in\n    x",
             "3:5: expected indented let declaration; found 'x'. Indent declarations further than 'let'.")>]
[<InlineData("(a, b) = (1, 2)",
             "2:1: expected name of a declaration; found '('. A pattern can only take a value apart inside a 'let'. Name the whole value here.")>]
[<InlineData("() = ()",
             "2:1: expected name of a declaration; found '('. A pattern can only take a value apart inside a 'let'. Name the whole value here.")>]
[<InlineData("a\u0661 = 1", "2:2: expected Elm token; found '\u0661'. Remove the unexpected character.")>]
[<InlineData("a\u00b2 = 1", "2:2: expected Elm token; found '\u00b2'. Remove the unexpected character.")>]
[<InlineData("", "2:1: expected declaration; found end of input. Add a type or a value. A module cannot be empty.")>]
let ``what only looks like Elm is refused`` (body: string, expected: string) =
    Assert.Equal(expected, string (errors ("module M exposing (..)\n" + body)).Head)

[<Fact>]
let ``each half of a character on its own takes a column, and both together take one`` () =
    // From numbers, because F# doesn't keep half a character in a literal.
    let column codes =
        let tokens, _ = codes |> List.map (char >> string) |> String.concat "" |> Lexer.scan
        (Seq.last tokens).Range.End.Column
    Assert.Equal(2, column [ 0xD83D ])
    Assert.Equal(2, column [ 0xDE00 ])
    Assert.Equal(3, column [ 0xD83D; 0xD83D; 0xDE00 ])
