/// The graph of functions, and the fingerprints that say whether code is the same.
module DotElm.Tests.FunctionsTests

open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.GenerateTests
open Xunit

let private shop =
    """module Shop exposing (..)
type Size = Small | Large (List Int)
price : Size -> Int
price size =
    case size of
        Small -> 5
        Large (first :: _) -> first * 2
        Large [] -> 0
order : Int -> Size -> { total : Int, note : String }
order count size =
    let
        each = price size
        all = count * each
    in
    { total = all, note = "for " ++ String.fromInt count }
even n = if n <= 0 then n == 0 else odd (n - 1)
odd n = if n <= 0 then False else even (n - 1)
swap ( a, b ) = ( b, a )
handed = List.map price [ Small ]
rounded = 1.5 + 2
"""

let private graph text =
    let modules = lower [ source "Shop" text ]
    Functions.Graph(
        Map.ofList [
            for KeyValue(_, owner) in modules do
                for definition in Definitions.ofModule owner do
                    definition.Name, definition
        ]
    )

let private name text (graph: Functions.Graph) =
    graph.Definitions.Keys |> Seq.find (fun name -> name.Module.Name = [ "Shop" ] && name.Name = text)

/// Only the names of this module.
let private own (names: GlobalName list) =
    names |> List.filter (fun name -> name.Module.Name = [ "Shop" ]) |> List.map _.Name

let private of' text (graph: Functions.Graph) = graph.Fingerprint [ name text graph ]

[<Fact>]
let ``it knows who uses a function and what that gets to`` () =
    let graph = graph shop
    let at text = name text graph
    Assert.Equal<string list>([ "handed"; "order" ], own (graph.UsedBy(at "price")))
    Assert.Equal<string list>([ "order"; "price" ], own (graph.Reached [ at "order" ]))
    Assert.Equal<string list>([ "even"; "odd" ], own (graph.Reached [ at "even" ]))
    Assert.Equal<string list>([ "even"; "odd" ], own (graph.Reaching [ at "odd" ]))
    Assert.Equal<string list>([ "handed"; "order"; "price" ], own (graph.Reaching [ at "price" ]))
    Assert.Contains(graph.Reached [ at "handed" ], fun name -> name.Module.Name = [ "List" ])

[<Fact>]
let ``a fingerprint stays when other code moves it or renumbers its names and types`` () =
    let before = graph shop
    let after =
        shop
        |> _.Replace("type Size", "-- A remark.\n\n\ntype Size")
        |> _.Replace(
            "price : Size",
            "extra : a -> b -> a\nextra x y =\n    let\n        z = x\n    in\n    z\nprice : Size"
        )
        |> graph
    for text in [ "price"; "order"; "even"; "odd"; "swap"; "handed"; "rounded" ] do
        Assert.True((of' text before = of' text after), text)

[<Fact>]
let ``a fingerprint changes with anything it can get to and with nothing else`` () =
    let before = graph shop
    let after = shop.Replace("first * 2", "first * 3") |> graph
    let changed =
        [ "price"; "order"; "even"; "odd"; "swap"; "handed"; "rounded" ]
        |> List.filter (fun text -> of' text before <> of' text after)
    Assert.Equal<string list>([ "price"; "order"; "handed" ], changed)
    let facts text (graph: Functions.Graph) = Functions.facts graph.Definitions[name text graph]
    Assert.Equal((facts "order" before).Own, (facts "order" after).Own)
    let odd = shop.Replace("then False else even", "then True else even") |> graph
    Assert.NotEqual(of' "even" before, of' "even" odd)

/// Whatever is written differently in the text of the core has another fingerprint.
[<Fact>]
let ``no small change goes unseen`` () =
    let text (graph: Functions.Graph) = [
        for name in graph.Definitions.Keys do
            if name.Module.Name = [ "Shop" ] then name.Name, (Functions.facts graph.Definitions[name]).Own
    ]
    let core text = lower [ source "Shop" text ] |> Map.toList |> List.find (fun (id, _) -> id.Name = [ "Shop" ]) |> snd
    let plain, before = CoreText.write (core shop), text (graph shop)
    let mutable seen = 0
    // Neighbouring changes are much alike.
    let chosen = Mutations.generate shop |> Seq.indexed |> Seq.filter (fun (index, _) -> index % 4 = 0)
    for _, change in chosen do
        let _, reply = Session.empty catalog.Value |> Session.update 1L [ Session.Replace(source "Shop" change.Source) ]
        if reply.Diagnostics.IsEmpty then
            let differs = CoreText.write (core change.Source) <> plain
            Assert.True((differs = (text (graph change.Source) <> before)), $"{change.Before} -> {change.After}")
            if differs then seen <- seen + 1
    Assert.True(seen > 10, string seen)
