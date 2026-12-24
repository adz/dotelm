/// Rules about functions that go along a list to its end, for lists of any length.
module DotElm.Tests.WalkTests

open System
open System.IO
open System.Text.Json
open Xunit

let private code =
    """module Walk exposing (..)


type alias Job =
    { waiting : List Int, running : List Int }


append : List Int -> List Int -> List Int
append first second =
    case first of
        [] ->
            second

        x :: xs ->
            x :: append xs second


total : List Int -> Int
total items =
    case items of
        [] ->
            0

        x :: xs ->
            x + total xs


without : Int -> List Int -> Maybe (List Int)
without target items =
    case items of
        [] ->
            Nothing

        x :: xs ->
            if x == target then
                Just xs

            else
                case without target xs of
                    Just rest ->
                        Just (x :: rest)

                    Nothing ->
                        Nothing


again : List Int -> List Int
again items =
    case items of
        [] ->
            []

        _ :: _ ->
            again items


type Phase
    = Busy
    | Ending
    | Ended


type alias Work =
    { phase : Phase, queue : List Int }


next : Work -> Work
next work =
    case work.phase of
        Ended ->
            work

        Busy ->
            case work.queue of
                [] ->
                    next { work | phase = Ending }

                _ :: rest ->
                    if rest == [] then
                        next { work | queue = rest, phase = Ending }

                    else
                        { work | queue = rest }

        Ending ->
            { work | phase = Ended }


start : Job -> Job
start job =
    { job | waiting = [], running = append job.waiting job.running }
"""

let private rules =
    """module Rules exposing (..)

import Walk exposing (Job, Phase(..), Work)


emptyOnlyFromEmpty : List Int -> List Int -> Bool
emptyOnlyFromEmpty a b =
    (Walk.append a b == []) == (a == [] && b == [])


startsWithTheFirst : Int -> List Int -> List Int -> Bool
startsWithTheFirst x a b =
    List.isEmpty (Walk.append (x :: a) b) == False


startedHasSome : Job -> Bool
startedHasSome job =
    (job.waiting == []) || ((Walk.start job).running /= [])


firstIsFound : Int -> List Int -> Bool
firstIsFound x items =
    Walk.without x (x :: items) /= Nothing


endsWithNothingLeft : Work -> Bool
endsWithNothingLeft work =
    (work.phase /= Busy) || ((Walk.next work).phase == Busy) == ((Walk.next work).queue /= [])


secondIsKept : List Int -> Bool
secondIsKept items =
    case items of
        first :: second :: rest ->
            Walk.append items [] /= [ first ]

        _ ->
            True


wrongEnding : Work -> Bool
wrongEnding work =
    (work.phase /= Busy) || ((Walk.next work).phase == Busy)


wrongSecond : List Int -> Bool
wrongSecond items =
    case items of
        _ :: _ :: _ :: rest ->
            rest == []

        _ ->
            True


wrongEmpty : List Int -> List Int -> Bool
wrongEmpty a b =
    (Walk.append a b == []) == (a == [])


canBeTooLarge : List Int -> Bool
canBeTooLarge items =
    Walk.total items == Walk.total items


neverEnds : List Int -> Bool
neverEnds items =
    Walk.again items == Walk.again items
"""

let private answers (rules: string) =
    let folder = Directory.CreateTempSubdirectory "dotelm-walks-"
    try
        for path, text in [ "src/Walk.elm", code; "checks/Rules.elm", rules ] do
            let path = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        let _, output, errors =
            VerificationTests.invoke [ "prove"; "--project"; folder.FullName; "--full"; "--format"; "json" ]
        Assert.True((errors = ""), errors)
        use found = JsonDocument.Parse output
        [
            for item in found.RootElement.GetProperty("diagnostics").EnumerateArray() ->
                item.GetProperty("id").GetString().Split(':', 4)[3],
                (item.GetProperty("code").GetString(), item.GetProperty("found").GetString())
        ]
        |> Map.ofList
    finally
        folder.Delete true

[<Fact>]
let ``rules about a walk are proved for lists of any length`` () =
    let found = answers rules
    let isProved name = fst found[name] = "Q001"
    let right = [
        "emptyOnlyFromEmpty"
        "startsWithTheFirst"
        "startedHasSome"
        "firstIsFound"
        "endsWithNothingLeft"
        "secondIsKept"
    ]
    for name in right do
        Assert.True(isProved name, name + ": " + snd found[name])
    // Adding up can pass the largest number, and a function that calls itself with the same list never answers.
    for name in [ "wrongEmpty"; "wrongEnding"; "wrongSecond"; "canBeTooLarge"; "neverEnds" ] do
        Assert.False(isProved name, name + ": " + snd found[name])
