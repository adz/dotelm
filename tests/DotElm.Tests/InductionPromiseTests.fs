/// Proofs by induction that need what other functions are already proved to promise.
module DotElm.Tests.InductionPromiseTests

open System
open System.IO
open System.Text.Json
open Xunit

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
