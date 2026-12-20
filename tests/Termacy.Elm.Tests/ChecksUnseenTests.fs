/// Defects found with rule projects the checker had not seen. The fixtures use different names so the fixes stay general.
module Termacy.Elm.Tests.ChecksUnseenTests

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.GenerateTests
open Xunit

let private rule = source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"

let private run sources =
    Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run(lower (rule :: sources))

[<Fact>]
let ``a guarded value handed to a function argument still appears`` () =
    let report = run [ source "Table" ("module Table exposing (Booking(..), Table, badCallback, goodCallback)\nimport Rule exposing (Rule)\ntype Table = Table Int Int\ntype Booking = Reserved Table | Declined String\nnotOverfull : Rule Table\nnotOverfull (Table used size) = used <= size\ngoodCallback : (Table -> b) -> Table -> b\ngoodCallback use table = use table\nbadCallback : (Table -> b) -> Int -> b\nbadCallback use n = use (Table n 1)\n") ]
    let names = report.Answers |> List.map (fun a -> a.Property.Name)
    Assert.Contains("badCallback/notOverfull", names)
    Assert.Contains("goodCallback/notOverfull", names)
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "badCallback/notOverfull")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "goodCallback/notOverfull")
    Assert.Equal(Checks.Verdict.Proved, good.Verdict)

[<Fact>]
let ``laws assume the rules of their guarded arguments`` () =
    let report = run [
        source "Table" ("module Table exposing (Table, add, taken)\nimport Rule exposing (Rule)\ntype Table = Table Int Int\nnotOverfull : Rule Table\nnotOverfull (Table used size) = used <= size\nsensible : Rule Table\nsensible (Table used size) = used >= 0 && size <= 100\ntaken : Table -> Int\ntaken (Table used _) = used\nadd : Int -> Table -> Table\nadd n ((Table used size) as t) = if n >= 0 && n <= size - used then Table (used + n) size else t\n")
        { source "Laws" "module Laws exposing (..)\nimport Table exposing (Table)\ntrueFromRule : Table -> Bool\ntrueFromRule t = Table.taken t <= 100\ntrueNeverLoses : Int -> Table -> Bool\ntrueNeverLoses n t = Table.taken (Table.add n t) >= Table.taken t\nfalseAlwaysAdds : Int -> Table -> Bool\nfalseAlwaysAdds n t = Table.taken (Table.add n t) == Table.taken t + n\n" with Path = "checks/Laws.elm" }
    ]
    let answer name = report.Answers |> List.find (fun a -> a.Property.Name = name)
    Assert.Equal(Checks.Verdict.Proved, (answer "trueFromRule").Verdict)
    Assert.Equal(Checks.Verdict.Proved, (answer "trueNeverLoses").Verdict)
    Assert.Equal(Checks.Verdict.Refuted, (answer "falseAlwaysAdds").Verdict)
