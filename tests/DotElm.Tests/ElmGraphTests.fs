/// The order of dependencies worked out in Elm is the F# one, and the same shortest cycle is named.
module DotElm.Tests.ElmGraphTests

open System
open DotElm
open DotElm.Compiler.Checking
open Xunit

let private elmList (items: 'item seq) = ElmList<'item>.Of(Seq.toArray items)
let private elmGraph (dependencies: int list array) = dependencies |> Seq.map (Seq.map int64 >> elmList) |> elmList
let private ints (list: ElmList<int64>) = list.ToArray() |> Array.map int |> List.ofArray

let private components dependencies =
    InElm.call "Graph" "components" [ elmGraph dependencies ] :?> ElmList<ElmList<int64>>
    |> _.ToArray()
    |> Array.map ints
    |> List.ofArray

let private shortestCycle (start: int) dependencies =
    match InElm.call "Graph" "shortestCycle" [ int64 start; elmGraph dependencies ] with
    | :? DotElm.Core.Maybe<ElmList<int64>>.Just as found -> Some(ints found.Item0)
    | _ -> None

let private same (dependencies: int list array) =
    let target node = dependencies[node]
    Assert.Equal<int list list>(Graph.components dependencies.Length target, components dependencies)
    for start in 0 .. min 9 (dependencies.Length - 1) do
        Assert.Equal<int list option>(Graph.shortestCycle start target, shortestCycle start dependencies)

[<Fact>]
let ``random graphs have the same groups and shortest cycles`` () =
    for seed in 1..2000 do
        let random = Random seed
        let count = random.Next(1, 10)
        let mostEdges = random.Next(1, 5)
        same (Array.init count (fun _ -> List.init (random.Next mostEdges) (fun _ -> random.Next count)))

[<Fact>]
let ``a long chain has the same groups`` () =
    let count = 20000
    same (Array.init count (fun node -> if node = count - 1 then [] else [ node + 1 ]))
    same (Array.init count (fun node -> [ (node + 1) % count ]))
