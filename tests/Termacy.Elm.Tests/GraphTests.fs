module Termacy.Elm.Tests.GraphTests

open Termacy.Elm.Compiler.Checking
open Xunit

let private from (edges: (int * int) list) node =
    edges |> List.filter (fst >> (=) node) |> List.map snd

[<Fact>]
let ``groups come after what they depend on`` () =
    let edges = [ 0, 2; 2, 1; 1, 2; 3, 0; 4, 4 ]
    Assert.Equal<int list list>([ [ 1; 2 ]; [ 0 ]; [ 3 ]; [ 4 ] ], Graph.components 5 (from edges))

[<Fact>]
let ``grouping matches reachability in random graphs`` () =
    for seed in 1..500 do
        let random = System.Random(seed: int)
        let count = random.Next(1, 9)

        let edges =
            [ for _ in 1 .. random.Next(0, 16) -> random.Next count, random.Next count ]

        let reaches = Array2D.init count count (fun a b -> List.contains (a, b) edges)

        for middle in 0 .. count - 1 do
            for a in 0 .. count - 1 do
                for b in 0 .. count - 1 do
                    if reaches[a, middle] && reaches[middle, b] then
                        reaches[a, b] <- true

        let groups = Graph.components count (from edges)
        Assert.Equal<int list>([ 0 .. count - 1 ], groups |> List.concat |> List.sort)
        let position = Array.zeroCreate count

        groups
        |> List.iteri (fun index group ->
            for node in group do
                position[node] <- index)

        for a in 0 .. count - 1 do
            for b in 0 .. count - 1 do
                if a <> b then
                    Assert.Equal((reaches[a, b] && reaches[b, a]), (position[a] = position[b]))

                    if reaches[a, b] then
                        Assert.True(position[b] <= position[a])

            match Graph.shortestCycle a (from edges) with
            | None -> Assert.False reaches[a, a]
            | Some steps ->
                Assert.Equal(a, steps.Head)
                Assert.Equal(a, List.last steps)

                for step in List.pairwise steps do
                    Assert.Contains(step, edges)

[<Fact>]
let ``a very long chain is no problem`` () =
    let groups =
        Graph.components 300_000 (fun node -> if node < 299_999 then [ node + 1 ] else [])

    Assert.Equal(300_000, groups.Length)
    Assert.Equal<int list>([ 299_999 ], groups.Head)
