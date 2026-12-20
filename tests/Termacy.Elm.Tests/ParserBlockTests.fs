module Termacy.Elm.Tests.ParserBlockTests

open System
open Xunit
open Termacy.Elm.Compiler

let private parsed source =
    match Parser.parseModule source with
    | Ok tree -> tree
    | Error errors -> failwith (errors |> List.map string |> String.concat "\n")

let private indent width (text: string) =
    text.Split('\n')
    |> Array.map (fun line -> String(' ', width) + line)
    |> String.concat "\n"

let private moduleText body =
    "module A exposing (..)\n\nprobe =\n" + body + "\n"

let private valueBody declaration =
    match declaration.Value with
    | ValueDeclaration(_, body) -> body
    | _ -> failwith "Expected a value declaration"

[<Fact>]
let ``record destructuring after tuple destructuring starts a new let binding`` () =
    let source =
        "module A exposing (..)\n\nswap pair =\n    let\n        ( x, y ) =\n            pair\n\n        { n } =\n            { n = 3 }\n    in\n    ( y, x )\n"

    let tree = parsed source

    match (tree.Declarations.Head |> valueBody).Value with
    | LetExpression([ { Value = ValueDeclaration(Destructuring { Value = TuplePattern [ _; _ ] }, _) }
                      { Value = ValueDeclaration(Destructuring { Value = RecordPattern [ name ] }, _) } ],
                    _) -> Assert.Equal("n", name.Value)
    | _ -> failwith "Expected two distinct destructuring bindings"

    Assert.True(
        SyntaxAssertions.withoutPositions tree =
            (tree |> Printer.printModule |> parsed |> SyntaxAssertions.withoutPositions)
    )

let private patterns =
    [| "record", "{ n }"
       "tuple", "(x, y)"
       "name", "name"
       "integer", "1"
       "string", "\"text\""
       "character", "'x'"
       "list", "[x, y]"
       "constructor", "Just x"
       "wildcard", "_"
       "unit", "()"
       "cons", "x :: xs"
       "alias", "(Just x as whole)"
       "empty list", "[]"
       "qualified constructor", "Maybe.Just x"
       "triple", "(x, y, z)" |]

[<Fact>]
let ``lambda argument patterns are continuations rather than block siblings`` () =
    for label, pattern in patterns do
        let source = "module A exposing (..)\nprobe = \\\n" + pattern + " -> 0\n"

        match Parser.parseModule source with
        | Ok _ -> failwith $"Accepted column-one lambda argument: {label}"
        | Error diagnostics ->
            Assert.Equal(3, diagnostics.Head.Range.Start.Line)
            Assert.Equal(1, diagnostics.Head.Range.Start.Column)

[<Theory>]
[<InlineData("module A exposing (..)\nprobe = case value of\n          -1 -> 0\n", 3)>]
[<InlineData("module A exposing (..)\nprobe = let\n          -1 = 0\n    in\n    0\n", 3)>]
let ``no pattern starts with a minus`` source line =
    match Parser.parseModule source with
    | Ok _ -> failwith "Accepted a negative pattern"
    | Error diagnostics ->
        Assert.Equal(line, diagnostics.Head.Range.Start.Line)
        Assert.Equal(11, diagnostics.Head.Range.Start.Column)

let private endings =
    [| "reference", "value"
       "integer", "42"
       "float", "1.2"
       "string", "\"text\""
       "multiline string", "\"\"\"first\nlast\"\"\""
       "character", "'x'"
       "unit", "()"
       "tuple", "(1, 2)"
       "list", "[1, 2]"
       "multiline list", "[ 1\n, 2\n]"
       "record", "{ n = 3 }"
       "record update", "{ r | n = 3 }"
       "field access", "r.n"
       "accessor", ".n"
       "operator function", "(+)"
       "application", "f value"
       "operator chain", "f value + g other"
       "negation", "-1"
       "if", "if True then 1 else 2"
       "else if", "if True then 1 else if False then 2 else 3"
       "lambda", "\\x -> x"
       "let", "let\n    nested = value\nin\nnested"
       "case", "case value of\n    Just x ->\n        x\n    Nothing ->\n        0"
       "grouping", "(value)"
       "if ending in record", "if True then value else { n = 3 }"
       "let ending in record", "let\n    nested = value\nin\n{ n = nested }"
       "case ending in record", "case value of\n    Just x ->\n        { n = x }\n    Nothing ->\n        { n = 0 }"
       "compound field access", "({ n = 3 }).n" |]

let private patternCategory pattern =
    match pattern.Value with
    | VariablePattern _ -> "name"
    | WildcardPattern -> "wildcard"
    | NumberPattern _ -> "integer"
    | StringPattern _ -> "string"
    | CharacterPattern _ -> "character"
    | ConstructorPattern(name, _) when name.Value.Length > 1 -> "qualified constructor"
    | ConstructorPattern _ -> "constructor"
    | UnitPattern -> "unit"
    | TuplePattern items -> if items.Length = 3 then "triple" else "tuple"
    | ListPattern [] -> "empty list"
    | ListPattern _ -> "list"
    | RecordPattern _ -> "record"
    | ConsPattern _ -> "cons"
    | AliasPattern _ -> "alias"

let private bindingCategory declaration =
    match declaration.Value with
    | ValueDeclaration(Named(_, []), _) -> "name"
    | ValueDeclaration(Named(_, _), _) -> "function"
    | ValueDeclaration(Destructuring pattern, _) -> patternCategory pattern
    | _ -> failwith "Expected a binding"

[<Fact>]
let ``every block sibling pattern follows every expression ending without becoming a continuation`` () =
    // Test both sides of each boundary, not just a fixed first binding. An
    // annotation is a declaration in a let block but has no expression body.
    let letHeads =
        Array.append
            (patterns
             |> Array.map (fun (label, pattern) ->
                 // A variable-led cons needs grouping in a let definition, where
                 // an initial bare name otherwise starts a function definition.
                 let head = if label = "cons" then "(" + pattern + ")" else pattern
                 label, head, false))
            [| "function", "function x", false
               "function", "function (Just x) { n }", false
               "name", "annotated", true |]

    let mutable visits = 0
    let mutable failures = 0
    let examples = ResizeArray<string>()

    let visit label action =
        visits <- visits + 1

        try
            action ()
        with error ->
            failures <- failures + 1

            if examples.Count < 8 then
                examples.Add(label + ": " + error.Message)

    for endingLabel, ending in endings do
        let bodyText = indent 12 ending
        let expected = moduleText bodyText |> parsed |> SyntaxAssertions.withoutPositions
        let expectedBody = expected.Declarations.Head |> valueBody

        for firstLabel, first, firstAnnotation in letHeads do
            for nextLabel, next, nextAnnotation in letHeads do
                visit $"let {firstLabel} / {endingLabel} / {nextLabel}" (fun () ->
                    let binding head annotation body =
                        (if annotation then "        annotated : Int\n" else "")
                        + "        "
                        + head
                        + " =\n"
                        + body

                    let source =
                        moduleText (
                            "    let\n"
                            + binding first firstAnnotation bodyText
                            + "\n\n"
                            + binding next nextAnnotation "            0"
                            + "\n    in\n    0"
                        )

                    let tree = source |> parsed |> SyntaxAssertions.withoutPositions

                    match (tree.Declarations.Head |> valueBody).Value with
                    | LetExpression(declarations, _) ->
                        Assert.Equal(
                            2 + (if firstAnnotation then 1 else 0) + (if nextAnnotation then 1 else 0),
                            declarations.Length
                        )

                        let bindings =
                            declarations
                            |> List.filter (fun declaration ->
                                match declaration.Value with
                                | ValueDeclaration _ -> true
                                | _ -> false)

                        Assert.Equal(2, bindings.Length)
                        Assert.Equal(firstLabel, bindingCategory bindings[0])
                        Assert.Equal(nextLabel, bindingCategory bindings[1])
                        Assert.Equal<Located<Expression>>(expectedBody, valueBody bindings[0])

                        match (valueBody bindings[1]).Value with
                        | NumberLiteral(Integer number) -> Assert.Equal(0I, number)
                        | _ -> failwith "Expected the second binding's own body"
                    | _ -> failwith "Expected the let block to retain both siblings")

        for firstLabel, first in patterns do
            for nextLabel, next in patterns do
                visit $"case {firstLabel} / {endingLabel} / {nextLabel}" (fun () ->
                    let source =
                        moduleText (
                            "    case value of\n        "
                            + first
                            + " ->\n"
                            + bodyText
                            + "\n\n        "
                            + next
                            + " ->\n            0"
                        )

                    let tree = source |> parsed |> SyntaxAssertions.withoutPositions

                    match (tree.Declarations.Head |> valueBody).Value with
                    | CaseExpression(_, [ firstBranch; nextBranch ]) ->
                        Assert.Equal(firstLabel, patternCategory firstBranch.Value.Pattern)
                        Assert.Equal(nextLabel, patternCategory nextBranch.Value.Pattern)
                        Assert.Equal<Located<Expression>>(expectedBody, firstBranch.Value.Body)

                        match nextBranch.Value.Body.Value with
                        | NumberLiteral(Integer number) -> Assert.Equal(0I, number)
                        | _ -> failwith "Expected the second branch's own body"
                    | _ -> failwith "Expected the case block to retain both siblings")

    Assert.Equal(
        endings.Length
        * (letHeads.Length * letHeads.Length + patterns.Length * patterns.Length),
        visits
    )

    Assert.True((failures = 0), $"{failures}/{visits} combinations failed:\n" + String.concat "\n" examples)
