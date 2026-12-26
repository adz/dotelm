/// A change is judged with only the part of the program that it can reach. That must give what the whole would.
module DotElm.Tests.SlicesTests

open System.IO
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

/// All that a report says, in a fixed order. How something was proved is left out, as that depends on which prover was
/// first.
let private words (report: Checks.Report) =
    let said (answer: Checks.Answer) =
        let found = answer.Diagnostic.Found
        if answer.Verdict = Checks.Verdict.Proved && found.StartsWith "proved: " then
            match found.IndexOf "; condition" with
            | -1 -> "proved"
            | start -> "proved" + found.Substring start
        else
            found
    report.Answers
    |> List.map (fun answer -> $"{answer.Property.Module.Name} { { answer.Diagnostic with Found = said answer } }")
    |> List.sort

[<Fact>]
let ``after each of many edits a checker that stays says word for word what a new one says`` () =
    let made () =
        Checks.Checker(
            Generated.library,
            Bootstrap.contents catalog.Value,
            TestSurroundings.current (),
            clock = TestSurroundings.calm,
            patience = TestSurroundings.patience
        )
    let staying = made ()
    let texts = [ "Level", level; "Tank", tank; "Laws", laws ]
    let edits = [
        for name, text in texts do
            for index, change in Mutations.generate text |> List.indexed do
                if index % 9 = 0 then name, change.Source
            // Everything below the first line moves, and nothing else changes.
            name, text.Replace("\nimport", "\n\nimport").Replace(")\n", ")\n\n\n")
            name, text
    ]
    // What is said about this one quotes a condition with its place in another module.
    let careless =
        source "Careless" "module Careless exposing (pour)\nimport Tank\npour : Int -> Int\npour n = Tank.fill n\n"
    let mutable files = careless :: program None
    let mutable modules = lower files
    let run (checker: Checks.Checker) = checker.Run(modules, quick = true)
    run staying |> ignore
    let all = staying.Judged
    let mutable tried, fewer = 0, 0
    for name, text in edits do
        let wanted = files |> List.map (fun file -> if file.Id.Name = [ name ] then { file with Text = text } else file)
        let _, reply = Session.empty catalog.Value |> Session.update 1L (List.map Session.Replace wanted)
        if reply.Diagnostics.IsEmpty then
            files <- wanted
            modules <- lower files |> sharing modules name
            let found = run staying
            tried <- tried + 1
            if staying.Judged < all then fewer <- fewer + 1
            let fresh, stayed = words (run (made ())), words found
            let onlyIn first second = List.except second first |> String.concat "\n"
            if fresh <> stayed then
                failwith $"{text}\nA new one:\n{onlyIn fresh stayed}\nThe one that stays:\n{onlyIn stayed fresh}"
    Assert.True(tried > 15, string tried)
    Assert.True(fewer > tried / 2, $"{fewer} of {tried}")

/// As on a computer with so much other work that a program needs a long time to start.
[<Fact>]
let ``a z3 that starts slowly gives the same answers to a checker with patience`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-slow-z3-"
    try
        let surroundings = TestSurroundings.current ()
        let slow = Path.Combine(folder.FullName, "z3")
        File.WriteAllText(slow, $"#!/bin/sh\nsleep 1.5\nexec '{ChecksZ3.findZ3 surroundings.Z3}' \"$@\"\n")
        File.SetUnixFileMode(slow, UnixFileMode.UserRead ||| UnixFileMode.UserExecute)
        let said surroundings =
            let checker =
                Checks.Checker(
                    Generated.library,
                    Bootstrap.contents catalog.Value,
                    surroundings,
                    clock = TestSurroundings.calm,
                    patience = TestSurroundings.patience
                )
            checker.Run(lower (program None), quick = true) |> words
        Assert.Equal<string list>(said surroundings, said { surroundings with Z3 = Some slow })
    finally
        folder.Delete true

[<Fact>]
let ``a checker that stays notices a file that comes and one that goes`` () =
    let made () =
        Checks.Checker(
            Generated.library,
            Bootstrap.contents catalog.Value,
            TestSurroundings.current (),
            clock = TestSurroundings.calm,
            patience = TestSurroundings.patience
        )
    let staying = made ()
    let wrong =
        source "Wrong" "module Wrong exposing (same)\nsame : Int -> Int\nsame n =\n    ensures result == n\n    n + 1\n"
    let before = lower (program None)
    let run (checker: Checks.Checker) modules = checker.Run(modules, quick = true) |> words
    let first = run staying before
    let more =
        lower (wrong :: program None) |> Map.map (fun id owner -> Map.tryFind id before |> Option.defaultValue owner)
    let found = run staying more
    Assert.Equal<string list>(run (made ()) more, found)
    Assert.NotEqual<string list>(first, found)
    Assert.Equal<string list>(first, run staying before)
