/// A change is judged with only the part of the program that it can reach. That must give what the whole would.
module DotElm.Tests.SlicesTests

open DotElm.Compiler
open DotElm.Compiler.Core
open DotElm.Compiler.Checking
open DotElm.Tests.GenerateTests
open Xunit

let private level =
    """module Level exposing (Level, amount, make, raise)
type Level = Level Int
invariant (Level n) -> n >= 0 && n <= 100
make : Int -> Level
make n =
    if n < 0 then
        Level 0
    else if n > 100 then
        Level 100
    else
        Level n
amount : Level -> Int
amount (Level n) =
    n
raise : Level -> Level
raise (Level n) =
    if n < 100 then Level (n + 1) else Level n
"""

let private tank =
    """module Tank exposing (fill, fillTwice, spare)
capped : Int -> Int
capped n =
    requires n >= 0
    ensures result <= 90
    if n > 90 then 90 else n
allowed : Int -> Bool
allowed n =
    n <= 90
fill : Int -> Int
fill n =
    requires n >= 0
    ensures allowed result
    capped n
fillTwice : Int -> Int
fillTwice n =
    if n >= 0 then fill (fill n) else 0
spare : Int -> Int
spare n =
    ensures result == n
    n
"""

let private laws =
    """module Laws exposing (raisingNeverLowers, fillsLittle)
import Level exposing (Level)
import Tank
raisingNeverLowers : Level -> Bool
raisingNeverLowers level =
    Level.amount (Level.raise level) >= Level.amount level
fillsLittle : Int -> Bool
fillsLittle n =
    Tank.fillTwice n <= 90
"""

let private program change = [
    let text name written = change |> Option.filter (fst >> (=) name) |> Option.map snd |> Option.defaultValue written
    source "Level" (text "Level" level)
    source "Tank" (text "Tank" tank)
    { source "Laws" (text "Laws" laws) with Path = "checks/Laws.elm" }
]

let private verdicts modules =
    Checks
        .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
        .Run(modules)
        .Answers
    |> List.map (fun answer -> answer.Property, answer.Verdict)
    |> Map.ofList

let private own = Set.ofList [ for file in program None -> file.Id ]

/// Modules that were not changed must be the same objects, as they are when a program is checked again.
let private sharing (before: Map<ModuleId, Module>) changed (after: Map<ModuleId, Module>) =
    after |> Map.map (fun id owner -> if id.Name = [ changed ] then owner else before[id])

[<Fact>]
let ``the part that a change can reach gives the verdicts of the whole program`` () =
    let before = lower (program None)
    let whole = Slices.whole own before
    let known = verdicts before
    let mutable smaller, tried = 0, 0
    for name, text in [ "Level", level; "Tank", tank; "Laws", laws ] do
        for index, change in Mutations.generate text |> List.indexed do
            // Neighbouring changes are much alike, and each costs all the proofs twice.
            if index % 5 = 0 then
                let files = program (Some(name, change.Source))
                let _, reply = Session.empty catalog.Value |> Session.update 1L (List.map Session.Replace files)
                if reply.Diagnostics.IsEmpty then
                    let after = lower files |> sharing before name
                    let _, part = Slices.around whole after
                    let found = verdicts part
                    tried <- tried + 1
                    if found.Count < known.Count then smaller <- smaller + 1
                    let together = Map.fold (fun all name verdict -> Map.add name verdict all) known found
                    Assert.True((together = verdicts after), $"{name}: {change.Before} -> {change.After}")
    Assert.True(tried > 20, string tried)
    Assert.True(smaller > tried / 2, $"{smaller} of {tried}")

[<Fact>]
let ``a function that only a condition names is reached through it`` () =
    let before = lower (program None)
    let text = tank.Replace("    n <= 90\n", "    n <= 9\n")
    let after = lower (program (Some("Tank", text))) |> sharing before "Tank"
    let _, part = Slices.around (Slices.whole own before) after
    let functions = [
        for owner in part.Values do
            if own.Contains owner.Id then for definition in Definitions.ofModule owner -> definition.Name.Name
    ]
    Assert.Contains("fill", functions)
    Assert.Contains("fillsLittle", functions)
    Assert.DoesNotContain("spare", functions)
    Assert.DoesNotContain("raisingNeverLowers", functions)
    let refuted = verdicts part |> Map.filter (fun _ verdict -> verdict = Checks.Verdict.Refuted)
    Assert.Equal<string list>([ "fill/ensures1" ], [ for name in refuted.Keys -> name.Name ])
