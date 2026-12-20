module Termacy.Elm.Tests.RecoveryTests

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.CheckingFixtures
open Xunit

let private run body =
    let fixture = MarkedSource.inModule body
    let report = Parser.parsePartial fixture.Text

    let result =
        Checker.checkModule (application [] fixture.Text |> Checker.withSyntax report) report.Tree.Value

    Assert.True result.Checked.IsNone
    fixture, report, result

/// The syntax errors, which the parser's own tests describe, and then every other error exactly.
let private finds syntaxErrors body expected =
    let fixture, report, result = run body
    Assert.Equal(syntaxErrors, report.Errors.Length)

    let syntax, others =
        result.Diagnostics |> List.partition (fun item -> item.Code = "P001")

    Assert.Equal<(SourceRange * string * string * string) list>(
        report.Errors
        |> List.map (fun error -> error.Range, error.Expected, error.Found, error.Hint),
        syntax
        |> List.map (fun item -> item.Range, item.Expected, item.Found, item.Hint)
    )

    sameErrors fixture expected others

    match result.Dependency with
    | Dependency.Blocked(_, None, ids) ->
        for error in syntax do
            Assert.Contains(error.Id, ids)
    | other -> failwith $"a damaged module gave {other}"

let private wrong = error 1 "T001" "Int" "Bool"
let private bad = "bad : Int\nbad = «True»\n"

[<Fact>]
let ``what can be read is still checked, and what cannot is not guessed at`` () =
    for syntaxErrors, body in
        [ 1, "broken = @\nuse = broken True\n" + bad
          1, "broken =\n    let\n        x = (\n    in\n    x\nuse = broken True\n" + bad
          3, "a = )\nfine = 1\nb = ]\nc = if\n" + bad + "all = [ a, b, c ]"
          1, "import Missing exposing (\nuse = Missing.value elsewhere\n" + bad
          1,
          "type alias User = { name }\nuse : User -> Int\nuse user = user.age\nmake = User 1 2\n"
          + bad
          1,
          "type Shape = Circle | @\nuse shape = case shape of\n        Circle -> 1\n        Square -> 2\n"
          + bad
          1, "infix left 5 (<+>) = \nuse = 1 <+> 2\n" + bad
          1, "broken : @\nbroken = 1\nuse = broken ++ 's'\n" + bad
          1, "broken : Int\nbroken = @\nuse = broken ++ 's'\n" + bad
          1, "(a, b = 1\nuse = a b c\n" + bad
          // The second definition is skipped along with the bracket it stands in.
          1, "broken = ( @\ninner = 1\n )\nuse = inner True\n" + bad ] do
        finds syntaxErrors body [ wrong ]

[<Fact>]
let ``names are still unknown when the damage could not have defined them`` () =
    finds 1 "broken = @\nuse = «missing»" [ error 1 "R001" "value in scope" "unknown value 'missing'" ]

    finds
        1
        "type alias User = { name }\nuse : «Missing»\nuse = 1"
        [ error 1 "R001" "type in scope" "unknown type 'Missing'" ]

[<Fact>]
let ``a module without damage parses to the same tree either way`` () =
    let text = (MarkedSource.inModule "same x = x").Text
    let report = Parser.parsePartial text
    Assert.Equal(parse text, report.Tree.Value)
    Assert.Empty report.Errors
    Assert.Empty report.Damage
    Assert.True((Parser.parsePartial "module M exposing (\nx = 1\n").Tree.IsNone)
