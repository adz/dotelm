/// Proofs by induction that need what other functions are already proved to promise.
module DotElm.Tests.InductionPromiseTests

open System
open System.IO
open System.Text.Json
open DotElm.Cli
open Xunit

let private invoke arguments =
    let code, output, errors = Screen.capture (fun () -> Program.main (List.toArray arguments))
    code, output, errors

let private code =
    """module Plan exposing (Plan(..), grown, one, other, wait)


type Plan
    = Growing Int
    | Both Plan Plan


grown : Int -> Int -> Int
grown times start =
    ensures result >= 0
    if start <= 0 then
        0

    else if times <= 0 then
        start

    else if start > 4611686018427387903 then
        9223372036854775807

    else
        grown (times - 1) (start * 2)


wait : Plan -> Int -> Int
wait plan times =
    ensures result >= 0
    case plan of
        Growing start ->
            grown times start

        Both left right ->
            max (wait left times) (wait right times)


one : Int -> Int
one n =
    ensures result > 7
    other n


other : Int -> Int
other n =
    ensures result > 7
    one n
"""

let private rules =
    """module Rules exposing (..)

import Plan exposing (Plan)


neverNegative : Plan -> Int -> Bool
neverNegative plan times =
    Plan.wait plan times >= 0


tooMuch : Plan -> Int -> Bool
tooMuch plan times =
    Plan.wait plan times >= 1
"""

let private answers (code: string) =
    let folder = Directory.CreateTempSubdirectory "dotelm-promises-"
    try
        for path, text in [ "src/Plan.elm", code; "checks/Rules.elm", rules ] do
            let path = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        let _, output, errors = invoke [ "prove"; "--project"; folder.FullName; "--full"; "--format"; "json" ]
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

let private isProved (found: Map<string, string * string>) name = fst found[name] = "Q001"

[<Fact>]
let ``induction uses what other functions are proved to promise`` () =
    let found = answers code
    Assert.True(isProved found "grown/ensures1")
    Assert.True(isProved found "wait/ensures1", snd found["wait/ensures1"])
    // This one waits for the promise of `wait`, which itself waited for the one of `grown`.
    Assert.True(isProved found "neverNegative", snd found["neverNegative"])
    Assert.False(isProved found "tooMuch")
    // Each would hold if the other did, but neither ever gives anything.
    Assert.False(isProved found "one/ensures1")
    Assert.False(isProved found "other/ensures1")

[<Fact>]
let ``a promise that does not hold is not proved from others`` () =
    let wait = "wait plan times =\n    ensures result >= "
    let found = answers (code.Replace(wait + "0", wait + "1"))
    Assert.False(isProved found "wait/ensures1")
    Assert.False(isProved found "tooMuch")
    let small = "    if start <= 0 then\n        "
    let found = answers (code.Replace(small + "0", small + "start"))
    Assert.False(isProved found "grown/ensures1")
    Assert.False(isProved found "wait/ensures1")
    Assert.False(isProved found "neverNegative")

let private decisions =
    """module Plan exposing (Decision(..), Plan(..), decide, wait)


type Plan
    = Growing Int
    | Both Plan Plan


type Decision
    = Stop
    | After Int (List Int)


isFine : Decision -> Bool
isFine decision =
    case decision of
        Stop ->
            True

        After delay _ ->
            delay >= 0


longer : Decision -> Decision -> Decision
longer one other =
    case ( one, other ) of
        ( After first notes, After second _ ) ->
            After (max first second) notes

        _ ->
            Stop


decide : Plan -> Int -> Decision
decide plan times =
    ensures isFine result
    case plan of
        Growing start ->
            if times > 3 then
                Stop

            else
                After (max 0 start) []

        Both one other ->
            longer (decide one times) (decide other times)


wait : Plan -> Int -> Int
wait plan times =
    case decide plan times of
        Stop ->
            0

        After delay _ ->
            delay
"""

[<Fact>]
let ``induction looks into a result that is one of a few cases`` () =
    let found = answers decisions
    Assert.True(isProved found "decide/ensures1", snd found["decide/ensures1"])
    Assert.True(isProved found "neverNegative", snd found["neverNegative"])
    Assert.False(isProved found "tooMuch")

[<Theory>]
[<InlineData("After (max 0 start) []", "After start []")>]
[<InlineData("After (max first second) notes", "After (max first second - 1) notes")>]
let ``one wrong case of a result is not proved`` (right: string) (wrong: string) =
    let found = answers (decisions.Replace(right, wrong))
    Assert.False(isProved found "decide/ensures1")
    Assert.False(isProved found "neverNegative")
