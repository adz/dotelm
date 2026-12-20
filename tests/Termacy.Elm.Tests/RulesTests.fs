module Termacy.Elm.Tests.RulesTests

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.GenerateTests
open Xunit

let private run text =
    let sources = [ source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"; source "Account" ("module Account exposing (Account, open, good, bad, wrap)\nimport Rule exposing (Rule)\n" + text) ]
    Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run(lower sources)

[<Fact>]
let ``source Rule annotations discover any name and prove each result obligation`` () =
    let report = run """type Account = Account Int
nonnegative : Rule Account
nonnegative (Account n) = n >= 0
bounded : Rule Account
bounded (Account n) = n <= 100
helper : Account -> Bool
helper _ = True
open : Account
open = Account 0
good : Account -> Account
good a = a
bad : Account -> Account
bad _ = Account (-1)
wrap : Account -> Maybe (Account, { value : Account })
wrap a = Just (a, { value = a })
"""
    Assert.True(report.Answers.Length >= 8, Checks.text report)
    Assert.DoesNotContain(report.Answers, fun a -> a.Property.Name.Contains "helper")
    for name in [ "open"; "good"; "wrap" ] do
        let answers = report.Answers |> List.filter (fun a -> a.Property.Name.StartsWith(name + "/"))
        Assert.Equal(2, answers.Length)
        for answer in answers do Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "bad/nonnegative")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)
    Assert.True(bad.Counterexample.IsSome)

[<Fact>]
let ``caller proofs follow provider validity and only reuse current answers`` () =
    let sources value = [ source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"; source "Box" ("module Box exposing (Box, make)\nimport Rule exposing (Rule)\ntype Box = Box Int\nvalid : Rule Box\nvalid (Box n) = n >= 0\nmake : Int -> Box\nmake _ = Box " + value); source "Client" "module Client exposing (relay)\nimport Box exposing (Box)\nrelay : Int -> Box\nrelay n = Box.make n" ]
    let checker = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value)
    let first = checker.Run(lower (sources "1"))
    let relay (report: Checks.Report) = report.Answers |> List.find (fun a -> a.Property.Name = "relay/valid")
    Assert.True((relay first).Verdict = Checks.Verdict.Proved, Checks.text first)
    let second = checker.Run(lower (sources "(-1)"))
    Assert.Equal(Checks.Verdict.Refuted, (second.Answers |> List.find (fun a -> a.Property.Name = "make/valid")).Verdict)
    Assert.Equal(Checks.Verdict.Refuted, (relay second).Verdict)
    Assert.True((relay second).Counterexample.IsSome)
    let third = checker.Run(lower (sources "1"))
    Assert.Equal(Checks.Verdict.Proved, (relay third).Verdict)
    let unchanged = checker.Run(lower (sources "1"))
    Assert.Equal(Checks.Verdict.Proved, (relay unchanged).Verdict)
    Assert.True(unchanged.Reused > 0)

[<Fact>]
let ``several ruled types do not invent unrelated result obligations`` () =
    let modules = lower [ source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"; source "Types" "module Types exposing (A, B, a, b)\nimport Rule exposing (Rule)\ntype A = A Int\ntype B = B Bool\nfirst : Rule A\nfirst (A n) = n >= 0\nsecond : Rule B\nsecond (B flag) = flag\na : A\na = A 1\nb : B\nb = B True" ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    Assert.Equal<string list>([ "a/first"; "b/second" ], report.Answers |> List.map (fun a -> a.Property.Name))

[<Fact>]
let ``contradictory rules cannot vacuously prove any producer`` () =
    let report = run """type Account = Account Int
positive : Rule Account
positive (Account n) = n > 0
negative : Rule Account
negative (Account n) = n < 0
open = Account 0
good a = a
bad a = a
wrap a = a
"""
    Assert.NotEmpty report.Answers
    Assert.DoesNotContain(report.Answers, fun a -> a.Verdict = Checks.Verdict.Proved)
    Assert.Contains(report.Answers, fun a -> a.Diagnostic.Found.Contains "contradict")

[<Fact>]
let ``the same predicates validate incoming data and bounded step examples check`` () =
    let root = System.IO.Path.GetFullPath(System.IO.Path.Combine(__SOURCE_DIRECTORY__, "../../examples/rules"))
    let files = [ "src/Rule.elm"; "src/Account.elm"; "src/Step.elm"; "checks/Steps.elm" ] |> List.map (fun path ->
        let text = System.IO.File.ReadAllText(System.IO.Path.Combine(root, path))
        { source (System.IO.Path.GetFileNameWithoutExtension path) text with Path = path })
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run(lower files)
    let incoming = report.Answers |> List.filter (fun a -> a.Property.Name.StartsWith "fromInt/")
    Assert.Equal(2, incoming.Length)
    for answer in incoming do Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)
    for name in [ "closedStaysClosed"; "counterRises"; "conserved"; "consistent"; "idsStayKnown"; "requestsMatch" ] do
        let answer = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
        Assert.True(answer.Diagnostic.Found.Contains "bounded", Checks.text report)

[<Fact>]
let ``rules on transparent or foreign declared types are explicit errors`` () =
    let modules = lower [ source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"; source "Public" "module Public exposing (T(..), invariant)\nimport Rule exposing (Rule)\ntype T = T Int\ninvariant : Rule T\ninvariant _ = True" ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("opaque", answer.Diagnostic.Found)
    Assert.Contains("hide", answer.Diagnostic.Hint)
