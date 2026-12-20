module Termacy.Elm.Tests.ParserTests

open System.IO
open Xunit
open Termacy.Elm.Compiler

let private parsed source =
    match Parser.parseModule source with
    | Ok tree -> tree
    | Error errors -> failwith (errors |> List.map string |> String.concat "\n")

[<Fact>]
let ``a module has typed positioned syntax and keeps comments`` () =
    let tree = parsed "module Example exposing (answer)\n\n-- documentation\nanswer = 42\n"
    Assert.True(tree.Header.Value.Name.Value = [ "Example" ])
    Assert.Equal(1, tree.Header.Range.Start.Line)
    Assert.Equal(1, tree.Header.Range.Start.Column)
    match tree.Declarations with
    | [ { Value = ValueDeclaration(Named(name, []), { Value = NumberLiteral(Integer value) }) } ] when value = 42I ->
        Assert.Equal("answer", name.Value)
    | _ -> failwith "Expected a named integer definition"
    Assert.Equal("-- documentation", tree.Comments.Head.Value.Text)
    Assert.Equal(3, tree.Comments.Head.Range.Start.Line)

[<Fact>]
let ``conditions precede a top level body and survive printing`` () =
    let tree =
        parsed
            "module Example exposing (..)\nwithdraw amount =\n    requires amount > 0\n    ensures result == amount\n    amount\n"
    let printed = Printer.printModule tree
    Assert.Contains("\n    requires ", printed)
    Assert.Contains("\n    ensures ", printed)
    Assert.True(SyntaxAssertions.withoutPositions tree = (printed |> parsed |> SyntaxAssertions.withoutPositions))

[<Theory>]
[<InlineData("requires")>]
[<InlineData("ensures")>]
[<InlineData("invariant")>]
let ``condition words remain ordinary Elm names`` (word: string) =
    let tree =
        parsed ($"module Example exposing (..)\n{word} value = value\nanswer = {word} True\nreference = {word}\n")
    Assert.All(
        tree.Declarations,
        fun declaration ->
            match declaration.Value with
            | ValueDeclaration _ -> ()
            | _ -> failwith "Changed an ordinary Elm binding"
    )

let vendorFiles () =
    Directory.GetFiles(
        Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../../vendor")),
        "*.elm",
        SearchOption.AllDirectories
    )
    |> Array.sort
    |> Array.map (fun path -> [| box path |])

[<Theory>]
[<MemberData(nameof vendorFiles)>]
let ``every vendored source parses`` (path: string) = parsed (File.ReadAllText path) |> ignore

[<Theory>]
[<MemberData(nameof vendorFiles)>]
let ``printed vendored trees parse to the same typed tree`` (path: string) =
    let tree = parsed (File.ReadAllText path)
    let again = tree |> Printer.printModule |> parsed
    Assert.True(SyntaxAssertions.withoutPositions tree = SyntaxAssertions.withoutPositions again, path)

[<Fact>]
let ``printer uses changed typed expressions rather than source or tokens`` () =
    let tree = parsed "module Example exposing (..)\nanswer = 42\n"
    let declarations =
        tree.Declarations
        |> List.map (fun declaration ->
            match declaration.Value with
            | ValueDeclaration(head, body) -> {
                declaration with
                    Value = ValueDeclaration(head, { body with Value = StringLiteral "fresh\nvalue" })
              }
            | _ -> failwith "Expected value declaration")
    let changed = { tree with Declarations = declarations }
    let printed = Printer.printModule changed
    Assert.DoesNotContain("42", printed)
    Assert.Contains("fresh\\nvalue", printed)
    Assert.True(SyntaxAssertions.withoutPositions changed = (printed |> parsed |> SyntaxAssertions.withoutPositions))

let private body source =
    match (parsed ("module Example exposing (..)\n" + source + "\n")).Declarations with
    | [ { Value = ValueDeclaration(_, expression) } ] -> expression.Value
    | _ -> failwith "Expected one value declaration"

[<Fact>]
let ``applications bind more tightly than flat operator chains`` () =
    match body "value = f x + g y * z" with
    | OperatorChain({ Value = Application({ Value = Reference f }, [ { Value = Reference x } ]) },
                    [ (plus, { Value = Application({ Value = Reference g }, [ { Value = Reference y } ]) })
                      (times, { Value = Reference z }) ]) ->
        Assert.True([ f.Value; x.Value; g.Value; y.Value; z.Value ] = [ [ "f" ]; [ "x" ]; [ "g" ]; [ "y" ]; [ "z" ] ])
        Assert.Equal("+", plus.Value)
        Assert.Equal("*", times.Value)
    | _ -> failwith "Expected a flat chain of applications"

[<Fact>]
let ``nested let case if and lambda preserve their structure`` () =
    let source =
        "value x =\n    let\n        a =\n            let\n                b = x\n            in\n            b\n    in\n    case a of\n        Just n ->\n            if n > 0 then (\\y -> y + n) else (\\_ -> 0)\n        Nothing ->\n            identity"
    match body source with
    | LetExpression([ { Value = ValueDeclaration(_, { Value = LetExpression([ _ ], { Value = Reference b }) }) } ],
                    {
                        Value = CaseExpression({ Value = Reference a },
                                               [ {
                                                     Value = {
                                                                 Pattern = {
                                                                               Value = ConstructorPattern(just,
                                                                                                          [ {
                                                                                                                Value = VariablePattern n
                                                                                                            } ])
                                                                           }
                                                                 Body = {
                                                                            Value = IfExpression({
                                                                                                     Value = OperatorChain _
                                                                                                 },
                                                                                                 {
                                                                                                     Value = Lambda([ _ ],
                                                                                                                    {
                                                                                                                        Value = OperatorChain _
                                                                                                                    })
                                                                                                 },
                                                                                                 {
                                                                                                     Value = Lambda([ {
                                                                                                                          Value = WildcardPattern
                                                                                                                      } ],
                                                                                                                    _)
                                                                                                 })
                                                                        }
                                                             }
                                                 }
                                                 {
                                                     Value = {
                                                                 Pattern = { Value = ConstructorPattern(nothing, []) }
                                                                 Body = { Value = Reference identity }
                                                             }
                                                 } ])
                    }) ->
        Assert.True(
            [ b.Value; a.Value; just.Value; nothing.Value; identity.Value ] = [
                [ "b" ]
                [ "a" ]
                [ "Just" ]
                [ "Nothing" ]
                [ "identity" ]
            ]
        )
        Assert.Equal("n", n.Value)
    | _ -> failwith "Expected nested let/case/if/lambda syntax"
    let tree = parsed ("module Example exposing (..)\n" + source)
    Assert.True(
        SyntaxAssertions.withoutPositions tree =
            (tree |> Printer.printModule |> parsed |> SyntaxAssertions.withoutPositions)
    )

[<Fact>]
let ``records distinguish construction replacement access and accessors`` () =
    match body "value = [{ person | name = \"Ada\" }.name, .age, { x = 1 }, person.address.city]" with
    | ListExpression [ {
                           Value = FieldAccess({
                                                   Value = RecordUpdate(person,
                                                                        [ {
                                                                              Value = {
                                                                                          Name = name
                                                                                          Expression = {
                                                                                                           Value = StringLiteral "Ada"
                                                                                                       }
                                                                                      }
                                                                          } ])
                                               },
                                               field)
                       }
                       { Value = Accessor age }
                       { Value = RecordExpression [ _ ] }
                       { Value = FieldAccess({ Value = FieldAccess({ Value = Reference reference }, address) }, city) } ] ->
        Assert.True(
            [ person.Value; name.Value; field.Value; age.Value; address.Value; city.Value ] = [
                "person"
                "name"
                "name"
                "age"
                "address"
                "city"
            ]
        )
        Assert.True(reference.Value = [ "person" ])
    | _ -> failwith "Expected record forms"

[<Fact>]
let ``every pattern form has typed structure`` () =
    let source = "value (Just x) _ 1 \"s\" '😀' () (a,b) [c,d] {field} (h :: t as all) = x"
    match (parsed ("module Example exposing (..)\n" + source)).Declarations.Head.Value with
    | ValueDeclaration(Named(_,
                             [ { Value = ConstructorPattern(just, [ { Value = VariablePattern x } ]) }
                               { Value = WildcardPattern }
                               { Value = NumberPattern(Integer number) }
                               { Value = StringPattern "s" }
                               { Value = CharacterPattern rune }
                               { Value = UnitPattern }
                               { Value = TuplePattern [ { Value = VariablePattern _ }; { Value = VariablePattern _ } ] }
                               { Value = ListPattern [ _; _ ] }
                               { Value = RecordPattern [ field ] }
                               {
                                   Value = AliasPattern({
                                                            Value = ConsPattern({ Value = VariablePattern _ },
                                                                                { Value = VariablePattern _ })
                                                        },
                                                        all)
                               } ]),
                       _) ->
        Assert.True(just.Value = [ "Just" ])
        Assert.Equal("x", x.Value)
        Assert.Equal(1I, number)
        Assert.Equal(0x1F600, rune.Value)
        Assert.Equal("field", field.Value)
        Assert.Equal("all", all.Value)
    | _ -> failwith "Expected every pattern form"
    let tree = parsed ("module Example exposing (..)\n" + source)
    Assert.True(
        SyntaxAssertions.withoutPositions tree =
            (tree |> Printer.printModule |> parsed |> SyntaxAssertions.withoutPositions)
    )

[<Fact>]
let ``every type and declaration form has typed structure`` () =
    let tree =
        parsed
            "port module Example exposing (Thing(..), row, (+))\nimport Other.Module as Other exposing (Thing)\ntype Thing a = Thing a | Empty\ntype alias Row a = { a | field : List (Maybe a), next : () -> (a, Int) }\nport send : String -> Message\nrow : { field : Int }\nrow = { field = 1 }\ninfix left 6 (+) = add\n"
    Assert.Equal(Port, tree.Header.Value.Kind)
    match tree.Header.Value.Exposing.Value with
    | Explicit [ { Value = ExposedType(_, true) }; { Value = ExposedValue _ }; { Value = ExposedOperator _ } ] -> ()
    | _ -> failwith "Expected typed exports"
    Assert.True(tree.Imports.Head.Value.Name.Value = [ "Other"; "Module" ])
    Assert.Equal("Other", tree.Imports.Head.Value.Alias.Value.Value)
    match tree.Declarations |> List.map (fun d -> d.Value) with
    | [ CustomType(_,
                   [ _ ],
                   [ { Value = { Arguments = [ { Value = TypeVariable _ } ] } }; { Value = { Arguments = [] } } ])
        TypeAlias(_,
                  [ _ ],
                  {
                      Value = RecordType(Some _,
                                         [ {
                                               Value = {
                                                           Type = {
                                                                      Value = TypeApplication({ Value = TypeName list },
                                                                                              [ {
                                                                                                    Value = TypeApplication({
                                                                                                                                Value = TypeName maybe
                                                                                                                            },
                                                                                                                            [ {
                                                                                                                                  Value = TypeVariable _
                                                                                                                              } ])
                                                                                                } ])
                                                                  }
                                                       }
                                           }
                                           {
                                               Value = {
                                                           Type = {
                                                                      Value = FunctionType({ Value = UnitType },
                                                                                           {
                                                                                               Value = TupleType [ {
                                                                                                                       Value = TypeVariable _
                                                                                                                   }
                                                                                                                   {
                                                                                                                       Value = TypeName integer
                                                                                                                   } ]
                                                                                           })
                                                                  }
                                                       }
                                           } ])
                  })
        PortDeclaration(_, { Value = FunctionType _ })
        TypeAnnotation(_, { Value = RecordType(None, [ _ ]) })
        ValueDeclaration _
        InfixDeclaration(Left, 6, _, _) ] ->
        Assert.True([ list.Value; maybe.Value; integer.Value ] = [ [ "List" ]; [ "Maybe" ]; [ "Int" ] ])
    | _ -> failwith "Expected all type and declaration forms"
    Assert.True(
        SyntaxAssertions.withoutPositions tree =
            (tree |> Printer.printModule |> parsed |> SyntaxAssertions.withoutPositions)
    )

[<Fact>]
let ``three independent broken declarations give exactly three errors`` () =
    let source =
        "module Example exposing (..)\ngood = 1\nbadOne = if True then 1\nbetweenOne = 2\nbadTwo = [1,\nbetweenTwo = 3\nbadThree = \\x x\nlast = 4\n"
    match Parser.parseModule source with
    | Error errors ->
        Assert.Equal(3, errors.Length)
        Assert.True(errors |> List.map (fun error -> error.Expected) = [ "else"; "indented continuation"; "->" ])
        Assert.True(errors |> List.map (fun error -> error.Range.Start.Line) = [ 4; 6; 8 ])
        Assert.True(errors |> List.map (fun error -> error.Range.Start.Column) = [ 1; 1; 1 ])
    | Ok _ -> failwith "Expected three independent errors"

[<Fact>]
let ``numeric and text literals are decoded values rather than saved tokens`` () =
    match
        body "value = [0xFF, 6.022e23, \"\\u{0041}\\n\", \"\"\"multi\nline\"\"\", '😀', (), [], {}, (+), -2, f -3]"
    with
    | ListExpression [ { Value = NumberLiteral(Integer integer) }
                       { Value = NumberLiteral(FloatingPoint(significand, exponent)) }
                       { Value = StringLiteral "A\n" }
                       { Value = StringLiteral "multi\nline" }
                       { Value = CharacterLiteral rune }
                       { Value = UnitExpression }
                       { Value = ListExpression [] }
                       { Value = RecordExpression [] }
                       { Value = OperatorFunction plus }
                       { Value = Negation { Value = NumberLiteral(Integer negative) } }
                       { Value = Application(_, [ { Value = Negation _ } ]) } ] ->
        Assert.Equal(255I, integer)
        Assert.Equal(6022I, significand)
        Assert.Equal(20I, exponent)
        Assert.Equal(0x1F600, rune.Value)
        Assert.Equal("+", plus.Value)
        Assert.Equal(2I, negative)
    | _ -> failwith "Expected decoded literals and unary forms"

[<Fact>]
let ``function types and cons patterns associate to the right`` () =
    let tree = parsed "module Example exposing (..)\nf : A -> B -> C\nf (a :: b :: []) = a\n"
    match tree.Declarations |> List.map (fun d -> d.Value) with
    | [ TypeAnnotation(_,
                       {
                           Value = FunctionType({ Value = TypeName a },
                                                { Value = FunctionType({ Value = TypeName b }, { Value = TypeName c }) })
                       })
        ValueDeclaration(Named(_, [ { Value = ConsPattern(_, { Value = ConsPattern(_, { Value = ListPattern [] }) }) } ]),
                         _) ] -> Assert.True([ a.Value; b.Value; c.Value ] = [ [ "A" ]; [ "B" ]; [ "C" ] ])
    | _ -> failwith "Expected right-associated arrows and conses"

[<Fact>]
let ``printer encodes control characters from decoded values`` () =
    let tree = parsed "module Example exposing (..)\nx = [\"\\u{0000}\\u{001F}\", '\\u{007F}']\n"
    let printed = Printer.printModule tree
    Assert.Contains("\\u{0000}", printed)
    Assert.Contains("\\u{001F}", printed)
    Assert.Contains("\\u{007F}", printed)
    Assert.True(SyntaxAssertions.withoutPositions tree = (printed |> parsed |> SyntaxAssertions.withoutPositions))

[<Fact>]
let ``effect header entries and all associativities are typed`` () =
    let tree =
        parsed
            "effect module Example where { command = Out, subscription = In } exposing (..)\ninfix right 1 (<|) = apply\ninfix non 4 (==) = equal\n"
    match tree.Header.Value.Kind, tree.Declarations |> List.map (fun d -> d.Value) with
    | Effect [ { Value = { Name = first; Type = outType } }; { Value = { Name = second; Type = inType } } ],
      [ InfixDeclaration(Right, 1, _, _); InfixDeclaration(Non, 4, _, _) ] ->
        Assert.True(
            [ first.Value; outType.Value; second.Value; inType.Value ] = [ "command"; "Out"; "subscription"; "In" ]
        )
    | _ -> failwith "Expected effect metadata and associativity"

[<Fact>]
let ``ranges are exclusive and columns count Unicode scalars with CRLF`` () =
    let source = "module Example exposing (..)\r\nvalue = ('😀', 42)\r\n"
    let tree = parsed source
    let declaration = tree.Declarations.Head
    Assert.Equal(source.IndexOf("value"), declaration.Range.Start.Offset)
    Assert.Equal(2, declaration.Range.Start.Line)
    Assert.Equal(1, declaration.Range.Start.Column)
    Assert.Equal(18, declaration.Range.End.Column)
    match declaration.Value with
    | ValueDeclaration(Named(name, []), { Value = TupleExpression [ character; number ] }) ->
        Assert.Equal(6, name.Range.End.Column)
        Assert.Equal(10, character.Range.Start.Column)
        Assert.Equal(13, character.Range.End.Column)
        Assert.Equal(15, number.Range.Start.Column)
        Assert.Equal(17, number.Range.End.Column)
        Assert.Equal(source.IndexOf("42"), number.Range.Start.Offset)
    | _ -> failwith "Expected positioned tuple"
    Assert.Equal(3, tree.Range.End.Line)
    Assert.Equal(1, tree.Range.End.Column)

[<Fact>]
let ``ten thousand brackets return a bounded diagnostic`` () =
    let source = "module Example exposing (..)\nx = " + System.String('(', 10000) + "0" + System.String(')', 10000)
    match Parser.parseModule source with
    | Error [ error ] -> Assert.Contains("nesting", error.Expected)
    | Error _ -> failwith "One deeply nested expression must give one diagnostic"
    | Ok _ -> ()
