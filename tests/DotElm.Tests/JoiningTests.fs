module DotElm.Tests.JoiningTests

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.Libraries
open DotElm.Tests.Evaluator
open Xunit

let private home = { Package = "app"; Name = [ "M" ] }

let private inM body = { Id = home; Path = "src/M.elm"; Text = "module M exposing (..)\n" + body }

let private native = lazy (Generate.Library.load [ typeof<DotElm.Core.Order>.Assembly ])

let private joined body =
    let modules, interfaces = coreOf [ inM body ]
    let made = Joining.run native.Value modules
    let problems = [
        for KeyValue(_, item) in made do
            for problem in CoreCheck.run interfaces item do
                $"{problem.Path}: {problem.Message}"
    ]
    Assert.Equal<string list>([], problems)
    CoreText.write made[home]

let private running body =
    let modules, _ = coreOf [ inM body ]
    let it = { Module = home; Name = "it" }
    let image = Generated.image (Bootstrap.contents catalog.Value) modules [ it ]
    Assert.Equal("", String.Join("\n", Generated.verify image))
    let program = Generated.Running image
    program.Start()
    show (Evaluator(modules.Values, ignore).Value it), program

/// Rows of functions, with the functions of `List` that are still there when they are one loop.
let private rows = [
    "List.range 1 9 |> List.map (\\a -> a * 3) |> List.filter (\\a -> a > 6) |> List.sum", []
    "[ 4, 5, 6 ] |> List.map (\\a -> a + 1) |> List.foldl (::) []", [ "foldl" ]
    "[ 4, 5, 6 ] |> List.filter (\\a -> a > 4) |> List.length", [ "foldl" ]
    "[ 1.5, 2.5 ] |> List.map ((*) 2) |> List.product", [ "foldl" ]
    "List.range 3 1 |> List.sum", []
    "List.range 9223372036854775806 9223372036854775807 |> List.length", []
    "List.range -3 3 |> List.foldl (-) 10", []
    "let items = List.map String.length [ \"a\", \"bc\" ] in List.sum items", [ "foldl" ]
    "let items = List.map negate [ 1, 2 ] in let more = List.filter ((/=) 1) items in 5 - List.sum more", [ "foldl" ]
    // One that is made for the list itself, or is alone, stays as it was.
    "[ 1, 2 ] |> List.map negate", [ "map" ]
    "[ 1, 2 ] |> List.sum", [ "sum" ]
    // Used twice, or any number of times, it is worked out once.
    "let items = List.map negate [ 1, 2 ] in List.sum items + List.length items", [ "map"; "sum"; "length" ]
    "let items = List.map negate [ 1, 2 ] in List.map (\\a -> a + List.sum items) [ 3, 4 ]", [ "map"; "sum" ]
]

let private functions = [ "range"; "map"; "filter"; "foldl"; "sum"; "product"; "length" ]

[<Fact>]
let ``list functions in a row become one loop with the same value`` () =
    Assert.All(
        rows,
        fun (body, left) ->
            let body = $"it = {body}\n"
            let text = joined body
            for name in functions do
                Assert.True(text.Contains $"List.{name}" = List.contains name left, $"{name} in {body}{text}")
            let expected, program = running body
            Assert.Equal(expected, program.Show("M", "it"))
    )

/// Lists whose items cannot be worked out, and whose use is not reached.
let private unreached = [
    "if List.length [ 1 ] > 5 then List.sum items else 0"
    "case [ 1 ] of\n        [] -> List.sum items\n        _ -> 0"
    "if List.length [ 1 ] > 5 && List.sum items > 0 then 1 else 0"
]

[<Fact>]
let ``a list that is worked out for nothing still has its fault`` () =
    Assert.All(
        unreached,
        fun body ->
            let whole =
                $"it =\n    let\n        items = List.map (\\a -> a * a) [ 9223372036854775807 ]\n    in\n    {body}\n"
            let text = joined whole
            Assert.Contains("List.map", text)
            Assert.Contains("List.sum", text)
    )
