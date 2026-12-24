/// The trial prover: what it must never prove, and what it is there for.
module DotElm.Tests.ChecksOpenedTests

open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open Xunit

let private code =
    """module Bad exposing (append, below, count, down, endless, equalTo, first, isIn, last, sum, tag)


count : List Int -> Int
count items =
    ensures result >= 0
    case items of
        [] ->
            0

        _ :: rest ->
            1 + count rest


sum : List Int -> Int
sum items =
    ensures result == result
    case items of
        [] ->
            0

        x :: rest ->
            x + sum rest


below : List Int -> Int
below items =
    ensures result < 3
    case items of
        [] ->
            0

        _ :: rest ->
            if below rest < 2 then
                below rest + 1

            else
                3


append : List Int -> List Int -> List Int
append a b =
    ensures (result == []) == (a == [] && b == [])
    case a of
        [] ->
            b

        x :: rest ->
            x :: append rest b


endless : List Int -> Int
endless items =
    1 + endless (0 :: items)


down : Int -> Int
down n =
    if n <= 0 then
        0

    else
        down (n - 1)


first : List Int -> Int
first items =
    case items of
        [] ->
            0

        x :: _ ->
            x


last : List Int -> Int
last items =
    case items of
        [] ->
            0

        [ x ] ->
            x

        _ :: rest ->
            last rest


isIn : Int -> List Int -> Bool
isIn n items =
    case items of
        [] ->
            False

        x :: rest ->
            x == n || isIn n rest


equalTo : a -> a -> Bool
equalTo a b =
    a == b


tag : Int -> Int
tag n =
    modBy n 7
"""

let private rules =
    """module BadChecks exposing (..)

import Bad exposing (..)


falseAppendSwaps : List Int -> List Int -> Bool
falseAppendSwaps a b =
    append a b == append b a


falseLastIsFirst : List Int -> Bool
falseLastIsFirst items =
    last items == first items


falseEndless : List Int -> Bool
falseEndless items =
    endless items == endless items + 1


falseCountFits : List Int -> Bool
falseCountFits items =
    count items == count items


falseSumStays : Int -> List Int -> Bool
falseSumStays x items =
    sum (x :: items) - sum items == x


falseModulo : Int -> Bool
falseModulo n =
    tag n == tag n


falseIsInTail : Int -> List Int -> Bool
falseIsInTail n items =
    case items of
        [] ->
            True

        _ :: rest ->
            isIn n items == isIn n rest


falseDown : Int -> Bool
falseDown n =
    down n == 0


falseLong : List Int -> Bool
falseLong items =
    case items of
        _ :: _ :: _ :: _ :: _ :: _ :: _ :: _ ->
            False

        _ ->
            True


trueAppendNothing : List Int -> Bool
trueAppendNothing items =
    append items [] == items


trueAppendThrice : List Int -> List Int -> List Int -> Bool
trueAppendThrice a b c =
    append (append a b) c == append a (append b c)


trueIsInAppend : Int -> List Int -> List Int -> Bool
trueIsInAppend n a b =
    isIn n (append a b) == (isIn n a || isIn n b)
"""

let private source name text : SourceFile = {
    Id = { Package = "app"; Name = [ name ] }
    Path = $"src/{name}.elm"
    Text = text
}

/// What is proved, promises by the name of their function.
let private proved () =
    let catalog = Libraries.catalog.Value
    let snapshot, reply =
        Session.empty catalog
        |> Session.update 1L [ Session.Replace(source "Bad" code); Session.Replace(source "BadChecks" rules) ]
    Assert.True(reply.Diagnostics.IsEmpty, Diagnostics.text reply.Diagnostics)
    let modules = Session.modules snapshot |> Map.map (fun _ -> Lower.run (Bootstrap.meanings catalog) reply.Interfaces)
    let types = modules.Values |> Seq.collect _.Types |> Seq.map (fun item -> item.Name, item) |> Map.ofSeq
    let library = ChecksOpened.library ChecksPrimitives.views Set.empty types modules
    let all =
        modules.Values
        |> Seq.filter (fun owner -> owner.Id.Name = [ "BadChecks" ])
        |> Seq.collect Definitions.ofModule
        |> List.ofSeq
    let answers = ChecksOpened.prove (ChecksZ3.findZ3 None) 2000000 2 library modules all
    [
        for item, answer in answers.Promises do
            if answer.IsProved then item.Function.Name
        for rule, answer in answers.Rules do
            if answer.IsProved then rule.Name.Name
    ]
    |> List.sort

[<Fact>]
let ``only what is true is proved, and a sum that can grow too large is no proof`` () =
    Assert.Equal<string list>([ "append"; "trueAppendNothing"; "trueAppendThrice"; "trueIsInAppend" ], proved ())
