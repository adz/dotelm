module Termacy.Elm.Tests.InterfaceTests

open System
open System.Text
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.CheckingFixtures
open Xunit

let private contractOf (text: string) =
    let context = application [] text
    let result = Checker.checkModule context (parse text)

    match result.Dependency with
    | Dependency.Ready contract when result.Checked.IsSome -> contract
    | _ -> failwith (Diagnostics.text result.Diagnostics)

let private bytes text =
    Encoding.UTF8.GetString(Interfaces.canonical (contractOf text))

let private original =
    "module M exposing (Shape(..), Hidden, User, Pair, area, make, keep, get, id)\ntype Shape = Circle Float | Square Float\ntype Hidden = Hidden Int\ntype alias User = { name : String, age : Int }\ntype alias Pair a = ( a, a )\narea shape = case shape of\n        Circle r -> r * r\n        Square s -> s\nmake = Hidden 1\nkeep : a -> b -> a\nkeep x _ = x\nget r = r.name\nid : number -> number\nid x = x\n"

[<Fact>]
let ``changes no importer can notice keep an interface the same`` () =
    let expected = bytes original

    for before, after in
        [ "r * r", "r * r * 2"
          "make = Hidden 1", "-- A comment.\nmake = Hidden 2"
          "Circle r -> r * r", "Circle radius -> radius * radius"
          "keep : a -> b -> a", "keep : kept -> dropped -> kept"
          "type Hidden = Hidden Int", "type Hidden = Hidden Int | Other Float"
          "get r = r.name\n", "unused = 1\nget record = record.name\n" ] do
        let changed = original.Replace(before, after)
        Assert.NotEqual<string>(original, changed)
        Assert.Equal(expected, bytes changed)

    let lines = original.Split "\nmake = Hidden 1"
    Assert.Equal(expected, bytes (String.Join("", lines) + "make = Hidden 1\n"))

[<Fact>]
let ``every change an importer could notice changes an interface`` () =
    let expected = bytes original

    for before, after in
        [ "keep : a -> b -> a", "keep : a -> a -> a"
          "id : number -> number", "id : a -> a"
          "Circle Float | Square Float", "Square Float | Circle Float"
          "Circle Float | Square Float", "Circle Float | Square Float | Dot"
          "Shape(..)", "Shape"
          "name : String, age : Int", "age : Int, name : String"
          "name : String, age : Int", "name : String, age : Float"
          "( a, a )", "( a, a, a )"
          "type alias Pair a = ( a, a )", "type Pair a = Pair a a"
          "type Hidden = Hidden Int\n", "type Hidden = Hidden Int\ntype Extra = Extra\n"
          ", id)", ")"
          "get r = r.name", "get r = r.title"
          "get r = r.name", "get r = ( r.name ++ \"\" )" ] do
        let rest = if after.Contains "Dot" then "_ -> 0" else "Square s -> s"

        let changed =
            original
                .Replace(before, after)
                .Replace("Square s -> s", rest)
                .Replace(
                    "Hidden, User",
                    (if after.Contains "Extra" then
                         "Hidden, Extra(..), User"
                     else
                         "Hidden, User")
                )

        Assert.NotEqual<string>(original, changed)
        Assert.True((expected <> bytes changed), $"'{after}' looks the same as '{before}'")

[<Fact>]
let ``the order of a record's fields matters to its constructor`` () =
    let point fields =
        bytes $"module M exposing (Point)\ntype alias Point = {{ {fields} }}\n"

    Assert.NotEqual<string>(point "x : Int, y : Int", point "y : Int, x : Int")

[<Fact>]
let ``an operator's precedence, side and target belong to its interface`` () =
    let bytes side =
        let text =
            $"module M exposing ((<+>), join, other)\ninfix {side} (<+>) = join\njoin : Int -> Int -> Int\njoin a b = a\nother : Int -> Int -> Int\nother a b = a\n"

        let result =
            Checker.checkModule
                { application [] text with
                    AllowOperators = true }
                (parse text)

        match result.Dependency with
        | Dependency.Ready contract -> Encoding.UTF8.GetString(Interfaces.canonical contract)
        | _ -> failwith (Diagnostics.text result.Diagnostics)

    Assert.Equal(4, Set.count (set [ bytes "left 5"; bytes "right 5"; bytes "non 5"; bytes "left 6" ]))

[<Fact>]
let ``importers get whole types and nothing private`` () =
    let contract = contractOf original

    Assert.Equal<string list>(
        [ "Circle"; "Square"; "User"; "area"; "get"; "id"; "keep"; "make" ],
        contract.Values |> Map.toList |> List.map fst
    )

    Assert.Equal(TypeShape.Opaque, contract.Types["Hidden"].Shape)

    let hiding =
        contractOf "module M exposing (make, get)\ntype Private = Private Int\nmake = Private 1\nget (Private n) = n\n"

    Assert.Equal("M.Private", TypeText.scheme hiding.Values["make"].Scheme)
    Assert.Empty hiding.Types

    Assert.Contains(
        hiding.ReferencedTypes,
        fun entry -> entry.Key.Name = "Private" && entry.Value.Shape = TypeShape.Opaque
    )

    let uses text expected =
        let fixture =
            MarkedSource.read ("module N exposing (..)\nimport M exposing (..)\n" + text)

        let context =
            { application [ contract; hiding ] fixture.Text with
                Source =
                    { Id = moduleId "app" "N"
                      Path = "M.elm"
                      Text = fixture.Text } }

        sameErrors
            fixture
            expected
            (Checker.checkModule
                (application [ contract ] fixture.Text
                 |> fun given -> { given with Source = context.Source })
                (parse fixture.Text))
                .Diagnostics

    uses "x = «Hidden» 1" [ error 1 "R001" "value in scope" "unknown value 'Hidden'" ]
    uses "x = get { name = 1, other = 2 }\ny = keep 1 'c'\nz = User \"Ann\" 3\nw : ( Int, Int ) -> Pair Int\nw p = p" []
    uses "x = id «\"s\"»" [ error 1 "T001" "number" "String" ]

    uses
        "x : { name : String, age : Int, more : Int }\nx = «User \"Ann\" 3»"
        [ error 1 "T001" "{ age : Int, more : Int, name : String }" "{ age : Int, name : String }" ]

    uses "x shape = case «shape» of\n        Circle _ -> 1" [ error 1 "C001" "exhaustive patterns" "missing Square _" ]

[<Fact>]
let ``a caller cannot change an interface through its bytes`` () =
    let contract = contractOf original
    let first = Interfaces.canonical contract
    let copy = Array.copy first
    first[0] <- 0uy
    Assert.Equal<byte array>(copy, Interfaces.canonical contract)
