module Termacy.Elm.Tests.ResolveTypeTests

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.MarkedSource
open Termacy.Elm.Tests.CheckingFixtures
open Xunit

let private run source =
    Resolve.run (application [] source) (parse source)

let private rejects body expected =
    let fixture = inModule body
    sameErrors fixture expected (run fixture.Text).Diagnostics

let private accepts body =
    let result = run (inModule body).Text
    Assert.Equal("", Diagnostics.text result.Diagnostics)
    result.Value

let private constructor' name (resolved: ResolvedModule) =
    TypeText.scheme resolved.StaticValues[name].Scheme

let private annotated body =
    let resolved = accepts (body + "\nsubject = ()")
    let binding = resolved.Groups |> List.collect _.Bindings |> List.head
    TypeText.scheme binding.Annotation.Value

[<Fact>]
let ``constructors take their arguments in the order written`` () =
    let resolved =
        accepts
            "type Box a = Box a\ntype Pair b a = Pair a b\ntype alias User = { name : String, age : Int }\ntype alias Cell a = { next : a, count : Int }\ntype alias Number = Int"

    for name, expected in
        [ "Box", "a -> M.Box a"
          "Pair", "a -> b -> M.Pair b a"
          "User", "String -> Int -> { age : Int, name : String }"
          "Cell", "a -> Int -> { count : Int, next : a }" ] do
        Assert.Equal(expected, constructor' name resolved)

    Assert.Equal(ValueKind.RecordConstructor [ "name"; "age" ], resolved.StaticValues["User"].Kind)
    Assert.Equal(ValueKind.Constructor(global' "app" "M" "Box", 0), resolved.StaticValues["Box"].Kind)
    Assert.False(resolved.StaticValues.ContainsKey "Number")

[<Fact>]
let ``aliases disappear wherever they are used`` () =
    for declarations, written, expected in
        [ "type alias Id = Int", "Id -> Id", "Int -> Int"
          "type alias Pair a = (a, a)", "Pair (Pair Int)", "((Int, Int), (Int, Int))"
          "type alias Swap a b = (b, a)", "Swap Int String", "(String, Int)"
          "type alias Named r = { r | name : String }",
          "Named { age : Int } -> Named a",
          "{ age : Int, name : String } -> { r | name : String }"
          "type alias Named r = { r | name : String }\ntype alias Both r = Named { r | age : Int }",
          "Both a -> a",
          "{ r | age : Int, name : String } -> r"
          "type alias Handler a = a -> Result String a", "Handler Int", "Int -> Result.Result String Int"
          "type alias Later = Sooner\ntype alias Sooner = Bool", "Later", "Bool" ] do
        Assert.Equal(expected, annotated $"{declarations}\nsubject : {written}")

[<Fact>]
let ``the names of variables set their constraints`` () =
    Assert.Equal(
        "number -> number1 -> comparable -> appendable -> compappend -> a",
        annotated "subject : number -> number2 -> comparableKey -> appendable -> compappend -> x"
    )

    Assert.Equal("comparable -> M.Key comparable", constructor' "Key" (accepts "type Key comparable = Key comparable"))

[<Fact>]
let ``recursion through a custom type is fine, and through aliases alone is not`` () =
    let resolved =
        accepts
            "type alias Link = { next : Node }\ntype Node = Node (Maybe Link)\ntype Tree a = Leaf | Branch (Tree a) a (Tree a)\ntype Odd a = Odd (Even a)\ntype Even a = Even (Odd a) | Zero"

    Assert.Equal("Maybe.Maybe { next : M.Node } -> M.Node", constructor' "Node" resolved)
    Assert.Equal("M.Node -> { next : M.Node }", constructor' "Link" resolved)

    let loop path =
        error 1 "R006" "nonrecursive type alias" path

    rejects "type alias «Loop» = List Loop" [ loop "Loop -> Loop" ]
    rejects "type alias «A» = B\ntype alias B = { a : C }\ntype alias C = Maybe A" [ loop "A -> B -> C -> A" ]
    rejects "type alias Out = Loop\ntype alias «Loop» = List Loop" [ loop "Loop -> Loop" ]

[<Fact>]
let ``types are given the arguments they declare`` () =
    rejects "type alias Bad = «Maybe»" [ error 1 "R005" "1 type argument" "0 type arguments" ]

    rejects
        "f : «Maybe Int Int» -> «2:Int Int»\nf = 1"
        [ error 1 "R005" "1 type argument" "2 type arguments"
          error 2 "R005" "0 type arguments" "1 type argument" ]

    rejects "f : «a Int»\nf = 1" [ error 1 "R005" "0 type arguments" "1 type argument" ]

    rejects
        "type alias Pair a b = (a, b)\nf : «Pair Int»\nf = 1"
        [ error 1 "R005" "2 type arguments" "1 type argument" ]

    rejects "f : «(Int, Int, Int, Int)»\nf = 1" [ error 1 "R014" "2 or 3 tuple items" "4 tuple items" ]
    rejects "type alias Named r = { r | name : String }\nf : «Named Int»\nf = 1" [ error 1 "T001" "record type" "Int" ]

[<Fact>]
let ``declared type variables are bound, used and distinct`` () =
    rejects "type Box = Box «a»" [ error 1 "R001" "bound type variable" "unbound type variable 'a'" ]
    rejects "type alias Open = { «r» | x : Int }" [ error 1 "R001" "bound type variable" "unbound type variable 'r'" ]
    rejects "type alias Same «a» = Int" [ error 1 "R015" "used type variable" "unused 'a'" ]
    accepts "type Phantom a = Phantom" |> ignore

    rejects
        "type Two «1:a» «2:a» = Two a"
        [ error 2 "R004" "unique type variable" "duplicate 'a'"
          |> near 1 "First binding of 'a'." ]

[<Fact>]
let ``declared names are distinct`` () =
    let again expected name =
        error 2 "R004" expected $"duplicate '{name}'"
        |> near 1 $"First binding of '{name}'."

    rejects "type «1:T» = A\ntype «2:T» = B" [ again "unique type name" "T" ]
    rejects "type T = «1:A»\ntype U = «2:A»" [ again "unique constructor name" "A" ]
    rejects "type T = «1:User»\ntype alias «2:User» = { name : String }" [ again "unique constructor name" "User" ]
    rejects "type alias User = { «1:a» : Int, «2:a» : Int }\nf = User 1" [ again "unique field label" "a" ]

[<Fact>]
let ``an alias says which of its parameters must be records`` () =
    let resolved =
        accepts "type alias Named r a = { r | name : a }\ntype alias Outer r = Named r Int"

    let only name =
        resolved.Types[global' "app" "M" name].Parameters |> List.map _.RecordOnly

    Assert.Equal<bool list>([ true; false ], only "Named")
    Assert.Equal<bool list>([ true ], only "Outer")
