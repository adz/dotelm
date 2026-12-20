namespace Termacy.Elm.Tests

open System
open System.Diagnostics
open Termacy.Elm.Tests.GenerateTests
open Xunit

/// Run by themselves, after the others: .NET looks at every call in progress whenever it collects garbage, so a very deep
/// recursion slows everything beside it, and other tests have time limits.
[<CollectionDefinition("alone", DisableParallelization = true)>]
type Alone() = class end

[<Collection "alone">]
type RecursionTests() =
    [<Fact>]
    member _.``other recursion goes far deeper than one stack``() =
        shows "100000" "count n = if n == 0 then 0 else 1 + count (n - 1)\nit = count 100000"

        shows
            "True"
            "even n = if n == 0 then True else not (odd (n - 1))\nodd n = if n == 0 then False else not (even (n - 1))\nit = even 100000"

        shows
            "100000"
            "through f n = if n == 0 then 0 else 1 + f n\ndown n = through (\\m -> down (m - 1)) n\nit = down 100000 "

        shows
            "100000"
            "type Step = Step (Step -> Int -> Int)\ndown (Step next) n = if n == 0 then 0 else 1 + next (Step next) (n - 1)\nit = down (Step down) 100000"

        shows
            "100000"
            "type Tree = Leaf | Node Tree Int\nmake n t = if n == 0 then t else make (n - 1) (Node t 1)\nsum t = case t of\n        Leaf -> 0\n        Node inner n -> n + sum inner\nit = sum (make 100000 Leaf)"

        shows "100000" "it = List.foldl (\\_ f -> \\x -> f (x + 1)) identity (List.range 1 100000) 0"
        shows "100000" "it = List.foldl (\\_ f -> \\x -> 1 + f x) identity (List.range 1 100000) 0"

    [<Fact>]
    member _.``recursion without end is a fault, and the host carries on``() =
        let clock = Stopwatch.StartNew()

        Assert.StartsWith(
            "src/M.elm:2:13: F007: expected calls that end",
            fault "forever n = 1 + forever (n + 1)\nit = forever 0"
        )
        // The same through a function held in a value, where no call names the function.
        Assert.Contains(
            "F007: expected calls that end",
            fault
                "type Step = Step (Step -> Int -> Int)\nforever (Step next) n = 1 + next (Step next) (n + 1)\nit = forever (Step forever) 0"
        )

        Assert.True(clock.Elapsed < TimeSpan.FromSeconds 10., $"{clock.Elapsed}")
        shows "3" "it = 1 + 2"
