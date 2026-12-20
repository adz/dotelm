module Termacy.Elm.Tests.TypeTextTests

open Termacy.Elm.Compiler.Checking
open Xunit

let private core = "elm/core@1.0.5"

let private named package home name arguments =
    Type.Named(
        { Module = { Package = package; Name = home }
          Name = name },
        arguments
    )

let private int = named core [ "Basics" ] "Int" []
let private list item = named core [ "List" ] "List" [ item ]
let private maybe item = named core [ "Maybe" ] "Maybe" [ item ]
let private var = Type.Variable
let private (-->) argument result = Type.Function(argument, result)

let private any id =
    { Id = id
      Constraint = Constraint.Any
      RecordOnly = false }

let private row id = { any id with RecordOnly = true }

let private limited constraint' id =
    { any id with Constraint = constraint' }

let private record tail fields = Type.Record(Map.ofList fields, tail)

let private scheme variables body =
    TypeText.scheme { Variables = variables; Body = body }

let private equal (expected: string) (actual: string) = Assert.Equal(expected, actual)

[<Fact>]
let ``arrows group to the right and need parentheses only on the left`` () =
    equal "a -> b -> a" (scheme [ any 1; any 2 ] (var 1 --> (var 2 --> var 1)))
    equal "(a -> b) -> a" (scheme [ any 1; any 2 ] ((var 1 --> var 2) --> var 1))
    equal "((a -> b) -> a) -> b" (scheme [ any 1; any 2 ] (((var 1 --> var 2) --> var 1) --> var 2))
    equal "List (a -> a)" (scheme [ any 1 ] (list (var 1 --> var 1)))

[<Fact>]
let ``applied types need parentheses only as arguments`` () =
    equal "List (List Int)" (scheme [] (list (list int)))
    equal "List Int -> Maybe.Maybe Int" (scheme [] (list int --> maybe int))
    equal "(List Int, (), Int -> Int)" (scheme [] (Type.Tuple [ list int; Type.Unit; int --> int ]))

[<Fact>]
let ``only elm/core's own primitives lose their module`` () =
    equal "Basics.Int" (scheme [] (named "app" [ "Basics" ] "Int" []))
    equal "Other.Int" (scheme [] (named core [ "Other" ] "Int" []))
    equal "Basics.Order" (scheme [] (named core [ "Basics" ] "Order" []))
    equal "Json.Decode.Decoder Int" (scheme [] (named "elm/json@1.1.3" [ "Json"; "Decode" ] "Decoder" [ int ]))

[<Fact>]
let ``records are sorted, and an open one names the rest`` () =
    equal "{}" (scheme [] (record None []))
    equal "{ B : Int, a : Int, b : Int }" (scheme [] (record None [ "b", int; "a", int; "B", int ]))

    equal
        "{ r | x : a, y : b } -> (a, b)"
        (scheme [ any 5; row 9; any 2 ] (record (Some 9) [ "y", var 2; "x", var 5 ] --> Type.Tuple [ var 5; var 2 ]))

[<Fact>]
let ``a row used again keeps its name, whether as a rest or alone`` () =
    equal
        "{ r | x : a } -> { s | x : a } -> r"
        (scheme [ any 1; row 2; row 3 ] (record (Some 2) [ "x", var 1 ] --> (record (Some 3) [ "x", var 1 ] --> var 2)))

    equal "r" (scheme [ row 4 ] (record (Some 4) []))

[<Fact>]
let ``variables with one constraint are counted separately from the others`` () =
    equal
        "number -> number1 -> comparable -> a -> compappend -> appendable -> number"
        (scheme
            [ limited Constraint.Number 1
              limited Constraint.Number 2
              limited Constraint.Comparable 3
              any 4
              limited Constraint.CompAppend 5
              limited Constraint.Appendable 6 ]
            (var 1 --> (var 2 --> (var 3 --> (var 4 --> (var 5 --> (var 6 --> var 1)))))))

[<Fact>]
let ``names after the alphabet skip the ones kept for rows`` () =
    let written =
        scheme [ for id in 1..25 -> any id ] (Type.Tuple [ for id in 1..25 -> var id ])

    equal "(a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, u, v, w, x, y, z, a1, b1)" written
    equal "(r, s, t, r1, s1)" (scheme [ for id in 1..5 -> row id ] (Type.Tuple [ for id in 1..5 -> var id ]))

[<Fact>]
let ``equal schemes read the same whatever their variables were called`` () =
    let one =
        { Variables = [ any 1; any 2 ]
          Body = var 1 --> var 2 }

    let other =
        { Variables = [ any 40; any 7 ]
          Body = var 7 --> var 40 }

    equal (TypeText.scheme one) (TypeText.scheme other)

    let number =
        { one with
            Variables = [ limited Constraint.Number 1; any 2 ] }

    Assert.NotEqual<string>(TypeText.scheme one, TypeText.scheme number)
    equal (TypeText.scheme one) (TypeText.scheme one)

[<Fact>]
let ``both sides of an error share their names`` () =
    let variables = Map.ofList [ 1, any 1; 2, any 2 ]
    Assert.Equal<string list>([ "a"; "a -> b" ], TypeText.monoAll variables [ var 1; var 1 --> var 2 ])
    Assert.Equal<string list>([ "a"; "b" ], TypeText.monoAll variables [ var 2; var 1 ])
    // The same number in another scope is another variable.
    equal "number" (TypeText.mono (Map.ofList [ 1, limited Constraint.Number 1 ]) (var 1))
