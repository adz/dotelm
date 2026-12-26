/// A proof is kept for as long as everything it rests on is the same, and not a moment longer.
module DotElm.Tests.KeptTests

open System
open DotElm.Compiler
open DotElm.Compiler.Core
open DotElm.Compiler.Checking
open DotElm.Tests.GenerateTests
open Xunit

let private checker () =
    Checks.Checker(
        Generated.library,
        Bootstrap.contents catalog.Value,
        TestSurroundings.current (),
        clock = TestSurroundings.calm,
        patience = TestSurroundings.patience
    )

let private verdict (report: Checks.Report) name =
    match report.Answers |> List.tryFind (fun answer -> answer.Property.Name = name) with
    | Some answer -> answer
    | None -> failwith $"{name} is not among {report.Answers |> List.map _.Property.Name}"

let private tank =
    """module Tank exposing (Level, fill, make, twice)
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
capped : Int -> Int
capped n =
    requires n >= 0
    ensures result <= 90
    if n > 90 then 90 else n
fill : Int -> Int
fill n =
    requires n >= 0
    ensures result >= 0 && result <= 90
    capped n
other : Int -> Int
other n =
    n
twice : List Int -> Int
twice items =
    ensures result >= 0
    case items of
        [] -> 0
        _ :: rest -> max 0 (twice rest)
"""

let private changed (before: string) (after: string) (text: string) =
    Assert.Contains(before, text)
    text.Replace(before, after)

[<Fact>]
let ``a proof survives what it does not rest on and its place moves along`` () =
    let checks = checker ()
    let first = checks.Run(lower [ source "Tank" tank ])
    for answer in first.Answers do
        Assert.True((answer.Verdict = Checks.Verdict.Proved), answer.Diagnostic.Found)
    let moved =
        tank
        |> changed "capped : Int -> Int\n" "-- A remark,\n-- and another.\ncapped : Int -> Int\n"
        |> changed "other n =\n    n\n" "other n =\n    let\n        more = n\n    in\n    more - 1\n"
    let modules = lower [ source "Tank" moved ]
    // Also in the quick tier, which could not prove the rule about lists by itself.
    Assert.Equal(Checks.Verdict.Unknown, (verdict ((checker ()).Run(modules, quick = true)) "twice/ensures1").Verdict)
    let second = checks.Run(modules, quick = true)
    Assert.True((second.Reused >= first.Answers.Length), $"{second.Reused} of {first.Answers.Length}")
    // The examples that show that two conditions and an invariant can be met are kept like the proofs.
    Assert.Equal(0, second.Replayed)
    let fresh = (checker ()).Run modules
    for answer in fresh.Answers do
        let kept = verdict second answer.Property.Name
        Assert.Equal(answer.Verdict, kept.Verdict)
        Assert.Equal(answer.Diagnostic.Range, kept.Diagnostic.Range)
        Assert.Equal(answer.Diagnostic.Id, kept.Diagnostic.Id)
        Assert.Equal(answer.Diagnostic.Found, kept.Diagnostic.Found)

/// Everything that a rule can rest on: its text, the function, what that calls, a condition of what it calls, the
/// invariant of a type, and the ways to make a value of an opaque type.
[<Theory>]
[<InlineData("ensures result >= 0 && result <= 90", "ensures result > 0 && result <= 90", "fill/ensures1")>]
[<InlineData("if n > 90 then 90 else n", "if n > 95 then 90 else n", "capped/ensures1")>]
[<InlineData("    capped n\n", "    capped n + 1\n", "fill/ensures1")>]
[<InlineData("n >= 0 && n <= 100", "n >= 0 && n <= 99", "make/Level.invariant1")>]
[<InlineData("rest -> max 0 (twice rest)", "rest -> min 0 (twice rest) - 1", "twice/ensures1")>]
let ``a proof is given up with anything that it rests on`` (before: string, after: string, name: string) =
    let checks = checker ()
    Assert.Equal(Checks.Verdict.Proved, (verdict (checks.Run(lower [ source "Tank" tank ])) name).Verdict)
    let report = checks.Run(lower [ source "Tank" (changed before after tank) ])
    let answer = verdict report name
    Assert.True((answer.Verdict <> Checks.Verdict.Proved), answer.Diagnostic.Found)

/// These proofs take something for granted that their own code does not say.
[<Theory>]
[<InlineData("requires n >= 1", "requires n >= 0", "low/ensures1")>]
[<InlineData("n <= 100", "n <= 101", "depth/ensures1")>]
[<InlineData("type Size = Small | Big", "type Size = Small | Big | Huge", "weight/ensures1")>]
let ``a proof is given up with what it takes for granted`` (before: string, after: string, name: string) =
    let text =
        """module Tank exposing (Level, Size(..), depth, low, make, weight)
type Level = Level Int
invariant (Level n) -> n >= 0 && n <= 100
make : Level
make = Level 0
depth : Level -> Int
depth (Level n) =
    ensures result <= 100
    n
low : Int -> Int
low n =
    requires n >= 1
    ensures result >= 1
    n
type Size = Small | Big
weight : Size -> Int
weight size =
    ensures result == 1
    if size == Small || size == Big then 1 else 2
"""
    let checks = checker ()
    Assert.Equal(Checks.Verdict.Proved, (verdict (checks.Run(lower [ source "Tank" text ])) name).Verdict)
    let answer = verdict (checks.Run(lower [ source "Tank" (changed before after text) ])) name
    Assert.True((answer.Verdict <> Checks.Verdict.Proved), answer.Diagnostic.Found)

[<Fact>]
let ``a rule about an opaque type is proved again when there is a new way to make one`` () =
    let law = {
        source "Laws" "module Laws exposing (..)\nimport Door\np : Door.Door -> Bool\np door = Door.isShut door" with
            Path = "checks/Laws.elm"
    }
    let door exposed =
        source
            "Door"
            ($"module Door exposing (Door, isShut, shut{exposed})\ntype Door = Open | Shut\nshut : Door\nshut = Shut\n"
             + "open : Door\nopen = Open\nisShut : Door -> Bool\nisShut door = door == Shut")
    let checks = checker ()
    checks.Run(lower [ law; door "" ]) |> ignore
    let after = checks.Run(lower [ law; door ", open" ])
    let fresh = (checker ()).Run(lower [ law; door ", open" ])
    Assert.Equal((verdict fresh "p").Verdict, (verdict after "p").Verdict)
    Assert.NotEqual(Checks.Verdict.Proved, (verdict after "p").Verdict)

/// The strongest test: whatever is changed, a checker that knows the program from before says what a new one says.
[<Fact>]
let ``after any small change the kept proofs and fresh ones agree`` () =
    let known = checker ()
    known.Run(lower [ source "Tank" tank ]) |> ignore
    let compiled =
        Mutations.generate tank
        |> List.choose (fun change ->
            let _, reply =
                Session.empty catalog.Value |> Session.update 1L [ Session.Replace(source "Tank" change.Source) ]
            if reply.Diagnostics.IsEmpty then Some change else None)
    Assert.True(compiled.Length > 40, string compiled.Length)
    // Neighbouring changes are of the same kinds, and each costs all the proofs from the start.
    let chosen = compiled |> List.indexed |> List.filter (fun (index, _) -> index % 8 = 0) |> List.map snd
    let mutable kept = 0
    for change in chosen do
        let modules = lower [ source "Tank" change.Source ]
        let make after =
            Checks.Checker(
                Generated.library,
                Bootstrap.contents catalog.Value,
                TestSurroundings.current (),
                ?after = after
            )
        let verdicts (report: Checks.Report) =
            report.Answers |> List.map (fun answer -> answer.Property.Name, answer.Verdict)
        let fresh, after = (make None).Run modules, (make (Some known)).Run modules
        kept <- kept + after.Reused
        Assert.True((verdicts fresh = verdicts after), $"{change.Before} -> {change.After}: {fresh} / {after}")
    Assert.True(kept > chosen.Length, $"{kept} proofs were kept")
