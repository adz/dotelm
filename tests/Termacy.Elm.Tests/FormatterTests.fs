module Termacy.Elm.Tests.FormatterTests

open System
open System.IO
open System.Text
open Termacy.Elm.Cli
open Termacy.Elm.Compiler
open Xunit

[<Fact>]
let ``official formatter moves condition comments and adds type separation`` () =
    let input = "module Account exposing (Account, keep)\ntype Account = Account Int\n--@ invariant (Account number) -> number >= 0\nkeep number =\n--@     requires number > 0\n--@     ensures result == number\n    number\n"
    let outcome = Format.formatText input
    Assert.Equal(None, outcome.Problem)
    Assert.Contains("    --@     requires number > 0", outcome.Text)
    Assert.Contains("\n\n--@ invariant", outcome.Text)

[<Fact>]
let ``condition formatting restores multiline conditions at the formatted body column`` () =
    let input = "module Account exposing (Account, keep)\ntype Account=Account Int\ninvariant (Account number) -> number>=0\nkeep number =\n  requires\n    number>0\n  ensures result==number\n  number\n"
    let outcome = Format.formatText input
    Assert.Equal(None, outcome.Problem)
    Assert.Equal(None, outcome.Left)
    Assert.Contains("keep number =\n    requires\n      number>0\n    ensures result==number\n    number", outcome.Text)
    Assert.Equal(outcome.Text, (Format.formatText outcome.Text).Text)

[<Fact>]
let ``formatting leaves a condition file untouched if its parsed tree would change`` () =
    let input = "module Account exposing (keep, Account)\ntype Account = Account Int\ninvariant _ -> True\nkeep number =\n    ensures result == number\n    number\n"
    let outcome = Format.formatText input
    Assert.Equal(input, outcome.Text)
    Assert.Contains("parsed tree", outcome.Left.Value)
    Assert.Equal(None, outcome.Problem)

[<Fact>]
let ``comment conversion is exactly reversible and leaves standard Elm`` () =
    let folder = Directory.CreateTempSubdirectory("termacy-conditions-convert-")
    let path = Path.Combine(folder.FullName, "Account.elm")
    let input = "module Account exposing (Account, keep)\r\ntype Account = Account Int\r\ninvariant (Account number) -> number >= 0\r\nkeep number =\r\n    requires\r\n        number > 0\r\n    ensures result == number\r\n    number\r\n"
    try
        File.WriteAllText(path, input)
        Assert.Equal(0, Program.main [| "convert"; "--to-comments"; path |])
        let converted = File.ReadAllText path
        Assert.Contains("--@     requires\r\n--@         number > 0", converted)
        Assert.True(Parser.parseModule converted |> Result.isOk)
        Assert.Equal(0, Program.main [| "convert"; "--from-comments"; path |])
        Assert.Equal(input, File.ReadAllText path)
    finally Directory.Delete(folder.FullName, true)

let private parsed text =
    match Parser.parseModule text with
    | Ok tree -> tree
    | Error errors -> failwith (errors |> List.map string |> String.concat "\n")

/// The tree with every position and every comment removed, so only what the code means is compared.
/// elm-format sorts `exposing (...)` lists, which changes no meaning, so those lists are sorted here.
let private exposedKey = function
    | ExposedValue id -> "v:" + id.Value
    | ExposedType (id, openConstructors) -> "t:" + id.Value + (if openConstructors then "(..)" else "")
    | ExposedOperator op -> "o:" + op.Value
let private sortExposing (exposing: Located<Exposing>) =
    match exposing.Value with
    | ExposeAll -> exposing
    | Explicit items ->
        { exposing with Value = Explicit (items |> List.sortBy (fun item -> exposedKey item.Value)) }
let private nowhere = { Start = { Offset = 0; Line = 0; Column = 0 }; End = { Offset = 0; Line = 0; Column = 0 } }
let private located value = { Value = value; Range = nowhere }
let private importName (import: Located<Import>) = String.concat "." import.Value.Name.Value

/// elm-format sorts imports, sorts their exposing lists, and drops a bare import when the same
/// module is also imported with exposing. All of that changes no meaning.
let private mergeExposing (imports: Located<Import> list) =
    let exposings = imports |> List.choose _.Value.Exposing
    if exposings |> List.exists (fun exposing -> exposing.Value = ExposeAll) then Some(located ExposeAll)
    else
        let items =
            exposings
            |> List.choose (fun exposing -> match exposing.Value with ExposeAll -> None | Explicit items -> Some items)
            |> List.concat
            |> List.distinctBy (fun item -> exposedKey item.Value)
            |> List.sortBy (fun item -> exposedKey item.Value)
        if List.isEmpty items then None else Some(located (Explicit items))

let private normalizeImports (imports: Located<Import> list) =
    imports
    |> List.groupBy importName
    |> List.sortBy fst
    |> List.map (fun (_, group) ->
        let first = group.Head
        located
            { Name = first.Value.Name
              Alias = group |> List.tryPick _.Value.Alias
              Exposing = mergeExposing group })

/// elm-format writes `1e-42` as `1.0e-42`; both mean the same number, so floating literals are
/// compared by their value, not by how many digits stand before the exponent.
let private canonicalNumber = function
    | Integer value -> Integer value
    | FloatingPoint (significand, exponent) ->
        let rec strip significand exponent =
            if significand = 0I || significand % 10I <> 0I then FloatingPoint(significand, exponent)
            else strip (significand / 10I) (exponent + 1I)
        strip significand exponent

let rec private normalizeExpression (expression: Located<Expression>) : Located<Expression> =
    let rebuild value = { expression with Value = value }
    match expression.Value with
    | Reference _ | NumberLiteral (Integer _) | StringLiteral _ | CharacterLiteral _ | UnitExpression
    | Accessor _ | OperatorFunction _ -> expression
    | NumberLiteral (FloatingPoint (significand, exponent)) ->
        rebuild (NumberLiteral (canonicalNumber (FloatingPoint (significand, exponent))))
    | TupleExpression items -> rebuild (TupleExpression (List.map normalizeExpression items))
    | ListExpression items -> rebuild (ListExpression (List.map normalizeExpression items))
    | RecordExpression fields ->
        rebuild (RecordExpression (fields |> List.map (fun field ->
            { field with Value = { field.Value with Expression = normalizeExpression field.Value.Expression } })))
    | RecordUpdate (id, fields) ->
        rebuild (RecordUpdate (id, fields |> List.map (fun field ->
            { field with Value = { field.Value with Expression = normalizeExpression field.Value.Expression } })))
    | FieldAccess (record, field) -> rebuild (FieldAccess (normalizeExpression record, field))
    | Application (head, arguments) ->
        rebuild (Application (normalizeExpression head, List.map normalizeExpression arguments))
    | OperatorChain (head, rest) ->
        rebuild
            (OperatorChain
                (normalizeExpression head, rest |> List.map (fun (op, value) -> op, normalizeExpression value)))
    | Negation value -> rebuild (Negation (normalizeExpression value))
    | IfExpression (condition, yes, no) ->
        rebuild (IfExpression (normalizeExpression condition, normalizeExpression yes, normalizeExpression no))
    | Lambda (arguments, body) ->
        rebuild (Lambda (List.map normalizePattern arguments, normalizeExpression body))
    | LetExpression (declarations, body) ->
        rebuild (LetExpression (List.map normalizeDeclaration declarations, normalizeExpression body))
    | CaseExpression (subject, branches) ->
        rebuild (CaseExpression (normalizeExpression subject, branches |> List.map (fun branch ->
            { branch with
                Value =
                    { branch.Value with
                        Pattern = normalizePattern branch.Value.Pattern
                        Body = normalizeExpression branch.Value.Body } })))

and private normalizePattern (pattern: Located<Pattern>) : Located<Pattern> =
    let rebuild value = { pattern with Value = value }
    match pattern.Value with
    | VariablePattern _ | WildcardPattern | StringPattern _ | CharacterPattern _ | UnitPattern
    | RecordPattern _ | NumberPattern (Integer _) -> pattern
    | NumberPattern (FloatingPoint (significand, exponent)) ->
        rebuild (NumberPattern (canonicalNumber (FloatingPoint (significand, exponent))))
    | ConstructorPattern (name, arguments) -> rebuild (ConstructorPattern (name, List.map normalizePattern arguments))
    | TuplePattern items -> rebuild (TuplePattern (List.map normalizePattern items))
    | ListPattern items -> rebuild (ListPattern (List.map normalizePattern items))
    | ConsPattern (head, tail) -> rebuild (ConsPattern (normalizePattern head, normalizePattern tail))
    | AliasPattern (inner, name) -> rebuild (AliasPattern (normalizePattern inner, name))

and private normalizeDeclaration (declaration: Located<Declaration>) : Located<Declaration> =
    let rebuild value = { declaration with Value = value }
    match declaration.Value with
    | ValueDeclaration (head, body) ->
        let head =
            match head with
            | Named (id, arguments) -> Named (id, List.map normalizePattern arguments)
            | Destructuring pattern -> Destructuring (normalizePattern pattern)
        rebuild (ValueDeclaration (head, normalizeExpression body))
    | ConditionedValue (head, conditions, body) ->
        let head = match head with Named(name, arguments) -> Named(name, List.map normalizePattern arguments) | Destructuring argument -> Destructuring(normalizePattern argument)
        rebuild (ConditionedValue(head, conditions |> List.map (fun condition -> { condition with Value = { condition.Value with Body = normalizeExpression condition.Value.Body } }), normalizeExpression body))
    | InvariantDeclaration (target, argument, body) -> rebuild (InvariantDeclaration(target, normalizePattern argument, normalizeExpression body))
    | TypeAnnotation _ | TypeAlias _ | CustomType _ | PortDeclaration _ | InfixDeclaration _ -> declaration

let private shape tree =
    let bare = { SyntaxAssertions.withoutPositions tree with Comments = [] }
    { bare with
        Header =
            { bare.Header with Value = { bare.Header.Value with Exposing = sortExposing bare.Header.Value.Exposing } }
        Imports = normalizeImports bare.Imports
        Declarations = bare.Declarations |> List.map normalizeDeclaration }

let private commentKinds tree = tree.Comments |> List.map (fun comment -> comment.Value.Kind)
let private lineCommentTexts tree =
    [ for comment in tree.Comments do
        if comment.Value.Kind = CommentKind.LineComment then comment.Value.Text.TrimEnd() ]

/// Formatting must keep the tree and the comments, and a second run must change nothing.
let private assertSafe text =
    let outcome = Format.formatText text
    match outcome.Problem with
    | Some problem -> failwith problem
    | None ->
        match outcome.Left with
        | Some _ -> Assert.Equal(text, outcome.Text)
        | None ->
            let before = parsed text
            let after = parsed outcome.Text
            Assert.Equal(shape before, shape after)
            Assert.Equal<CommentKind list>(commentKinds before, commentKinds after)
            Assert.Equal<string list>(lineCommentTexts before, lineCommentTexts after)
            let again = Format.formatText outcome.Text
            Assert.Equal(None, again.Problem)
            Assert.Equal(outcome.Text, again.Text)

let private elm (lines: string list) = String.concat "\n" lines

[<Fact>]
let ``formatText writes the standard layout`` () =
    let outcome = Format.formatText (elm [ "module A exposing (x)"; ""; "x=1" ])
    Assert.Equal(None, outcome.Left)
    Assert.Equal(None, outcome.Problem)
    Assert.Equal("module A exposing (x)\n\n\nx =\n    1\n", outcome.Text)

[<Fact>]
let ``formatText leaves a foreign module unchanged`` () =
    let text = elm [ "foreign module M exposing (f)"; ""; "type T"; ""; "f : T" ]
    let outcome = Format.formatText text
    Assert.Equal(Some "foreign module", outcome.Left)
    Assert.Equal(text, outcome.Text)

[<Fact>]
let ``formatText reports the compiler's error and leaves text that does not parse`` () =
    let text = elm [ "module A exposing (x)"; ""; "x =" ]
    let outcome = Format.formatText text
    Assert.Equal(text, outcome.Text)
    Assert.True(outcome.Problem.IsSome)
    Assert.Contains("expected", outcome.Problem.Value)

[<Fact>]
let ``formatting every repo Elm file keeps its tree and comments and is idempotent`` () =
    let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))
    let files =
        [ for folder in [ "vendor"; "examples"; "tests" ] do
            let path = Path.Combine(root, folder)
            if Directory.Exists path then
                let separator = string Path.DirectorySeparatorChar
                yield! Directory.GetFiles(path, "*.elm", SearchOption.AllDirectories)
                       |> Array.filter (fun file ->
                           not (file.Contains(separator + "bin" + separator)
                                || file.Contains(separator + "obj" + separator))) ]
        |> List.sort
    Assert.NotEmpty files
    for file in files do assertSafe (File.ReadAllText file)

[<Fact>]
let ``formatting every corpus case keeps its tree and comments and is idempotent`` () =
    let root = "/home/adam/projects/scratch/termacy-corpus/cases"
    Assert.True(Directory.Exists root, $"The corpus is missing at {root}")
    let files =
        Directory.GetFiles(root, "*.elm", SearchOption.AllDirectories)
        |> Array.filter (fun path -> not (path.Contains("held", StringComparison.Ordinal)))
        |> Array.sort
    Assert.NotEmpty files
    for file in files do assertSafe (File.ReadAllText file)

let private basePrograms =
    [ elm [ "module Basic exposing (value)"; ""; "import List"; ""; "value : Int"; "value ="
            "    List.sum [ 1, 2, 3 ]" ]
      elm [ "module Color exposing (Color, describe)"; ""; "type Color"; "    = Red"; "    | Green"; "    | Blue"; ""
            "describe : Color -> String"; "describe color ="; "    case color of"; "        Red ->"
            "            \"red\""
            ""; "        Green ->"; "            \"green\""; ""; "        Blue ->"; "            \"blue\"" ]
      elm [ "module Point exposing (move)"; ""; "type alias Point ="; "    { x : Int, y : Int }"; ""
            "move : Int -> Point -> Point"; "move dx point ="; "    { point | x = point.x + dx }"
            "        |> (\\p -> { p | y = p.y + 1 })" ]
      elm [ "module Pair exposing (sum)"; ""; "sum : ( Int, Int ) -> Int"; "sum pair ="; "    let"
            "        ( a, b ) ="; "            pair"; "    in"; "    a + b" ]
      elm [ "module Math exposing (area)"; ""; "area : Int -> Int -> Int"; "area width height ="
            "    width * height + 2 * width + 2 * height" ]
      elm [ "module Length exposing (length)"; ""; "length : List a -> Int"; "length list ="; "    case list of"
            "        [] ->"; "            0"; ""; "        _ :: rest ->"; "            1 + length rest" ]
      elm [ "module Access exposing (name)"; ""; "type alias Person ="; "    { name : String, age : Int }"; ""
            "name : Person -> String"; "name person ="; "    if person.age > 0 then"; "        person.name"
            "    else"; "        \"\"" ]
      elm [ "port module Sender exposing (send)"; ""; "port send : String -> Cmd msg" ]
      elm [ "module All exposing (..)"; ""; "value ="; "    1" ] ]

/// Puts one block comment in every gap between tokens and scrambles the layout, while keeping the
/// original line structure so the result still parses.
let private scrambleAndComment (rng: Random) (source: string) =
    let tokens, _ = Lexer.scan source
    let tokens = [| for token in tokens do if token.Kind <> Lexer.Kind.End then token |]
    let extra = rng.Next(0, 5)
    let builder = StringBuilder()
    let indent column = builder.Append(String(' ', if column <= 1 then 0 else column - 1 + extra)) |> ignore
    for index in 0 .. tokens.Length - 1 do
        let token = tokens[index]
        if index = 0 then indent token.Range.Start.Column
        else
            let previous = tokens[index - 1]
            // A qualified name or field access has no space around its dot, and our grammar
            // allows no comment between the dot and the name after it.
            let touchesDot = previous.Text = "." || token.Text = "."
            if touchesDot then ()
            elif token.Range.Start.Line = previous.Range.Start.Line then
                builder.Append(String(' ', rng.Next(1, 5))) |> ignore
            else
                for _ in 1 .. (token.Range.Start.Line - previous.Range.Start.Line) do builder.Append('\n') |> ignore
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
