module Termacy.Elm.Tests.RulesTests

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.GenerateTests
open Xunit

let private contractModule = """module Contract exposing (Contract, for1, for2, for3, for4)
type Contract = Contract
for1 : (a -> r) -> { requires : a -> Bool, ensures : a -> r -> Bool } -> Contract
for1 _ _ = Contract
for2 : (a -> b -> r) -> { requires : a -> b -> Bool, ensures : a -> b -> r -> Bool } -> Contract
for2 _ _ = Contract
for3 : (a -> b -> c -> r) -> { requires : a -> b -> c -> Bool, ensures : a -> b -> c -> r -> Bool } -> Contract
for3 _ _ = Contract
for4 : (a -> b -> c -> d -> r) -> { requires : a -> b -> c -> d -> Bool, ensures : a -> b -> c -> d -> r -> Bool } -> Contract
for4 _ _ = Contract
"""

let private contracts text =
    lower [ source "Contract" contractModule; source "Counter" ("module Counter exposing (increment)\nimport Contract exposing (Contract)\n" + text) ]

[<Fact>]
let ``ordinary Contract annotations check ensures under requires and retain overflow`` () =
    for condition, expected in [ "result > n", Checks.Verdict.Proved; "result == n", Checks.Verdict.Refuted ] do
        let modules = contracts ("""increment : Int -> Int
increment n = n + 1
success : Contract
success = Contract.for1 increment
    { requires = \n -> n < 9223372036854775807
    , ensures = \n result -> """ + condition + "\n    }")
        let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
        let answer = report.Answers |> List.tryFind (fun a -> a.Property.Name = "increment/success")
        Assert.True(answer.IsSome, Checks.text report)
        Assert.True(answer.Value.Verdict = expected, Checks.text report)
    let modules = contracts """increment : Int -> Int
increment n = n + 1
unsafe : Contract
unsafe = Contract.for1 increment { requires = always True, ensures = \_ _ -> True }
"""
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    Assert.Contains(report.Answers, fun a -> a.Property.Name = "increment/unsafe" && a.Verdict = Checks.Verdict.Refuted && a.Diagnostic.Found.Contains "F001")

[<Fact>]
let ``every project call meets requires at its branch including private and escaped uses`` () =
    let modules = contracts """increment : Int -> Int
increment n = n
success : Contract
success = Contract.for1 increment { requires = \n -> n > 0, ensures = \n result -> result == n }
bad : Int -> Int
bad n = increment n
good : Int -> Int
good n = if n > 0 then increment n else 0
escaped : Int -> Int
escaped = increment
partial : Int -> Int
partial = (\f -> f) increment
"""
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    for name, expected in [ "bad", Checks.Verdict.Refuted; "good", Checks.Verdict.Proved; "escaped", Checks.Verdict.Refuted; "partial", Checks.Verdict.Refuted ] do
        let answers = report.Answers |> List.filter (fun a -> a.Property.Name.StartsWith(name + "/requires/success"))
        Assert.NotEmpty answers
        for a in answers do
            Assert.True(a.Verdict = expected, Checks.text report)
            if expected = Checks.Verdict.Refuted then
                Assert.True(a.Counterexample.IsSome, Checks.text report)
                Assert.Contains("compiled", a.Diagnostic.Found)
                Assert.True(a.Diagnostic.Range.Start.Line > 5)

[<Fact>]
let ``contract predicates must be safe and jointly satisfiable`` () =
    for predicates, expected in [ "{ requires = always False, ensures = \\_ _ -> True }", "satisf"; "{ requires = \\n -> n + 1 > n, ensures = \\_ _ -> True }", "fault" ] do
        let modules = contracts ("increment : Int -> Int\nincrement n = n\nbroken : Contract\nbroken = Contract.for1 increment " + predicates)
        let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
        Assert.NotEmpty report.Answers
        Assert.DoesNotContain(report.Answers, fun a -> a.Verdict = Checks.Verdict.Proved)
        Assert.Contains(report.Answers, fun a -> a.Diagnostic.Found.Contains(expected))
    let modules = contracts """increment : Int -> Int
increment n = n
positive : Contract
positive = Contract.for1 increment { requires = \n -> n > 0, ensures = \n result -> result == n }
negative : Contract
negative = Contract.for1 increment { requires = \n -> n < 0, ensures = \n result -> result == n }
"""
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    Assert.DoesNotContain(report.Answers, fun a -> a.Verdict = Checks.Verdict.Proved)
    Assert.Contains(report.Answers, fun a -> a.Diagnostic.Found.Contains("satisf"))

[<Fact>]
let ``contract computed function arguments give actionable errors`` () =
    let modules = contracts """increment : Int -> Int
increment n = n
invalid : Contract
invalid = Contract.for1 (\n -> increment n) { requires = always True, ensures = \_ _ -> True }
"""
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    Assert.Contains(report.Answers, fun a -> a.Verdict = Checks.Verdict.Unknown && a.Diagnostic.Found.Contains("top-level") && a.Diagnostic.Hint.Contains("Contract.for1"))

[<Fact>]
let ``rules of contracted results assume requires while calls still have obligations`` () =
    let modules = lower [ source "Contract" contractModule; source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"; source "Amount" """module Amount exposing (Amount, make)
import Rule exposing (Rule)
import Contract exposing (Contract)
type Amount = Amount Int
nonnegative : Rule Amount
nonnegative (Amount n) = n >= 0
make : Int -> Amount
make n = Amount n
creation : Contract
creation = Contract.for1 make { requires = \n -> n >= 0, ensures = \_ _ -> True }
""" ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    let rule = report.Answers |> List.find (fun a -> a.Property.Name = "make/nonnegative")
    Assert.True(rule.Verdict = Checks.Verdict.Proved, Checks.text report)

[<Fact>]
let ``contract callers name the current transitive prerequisite instead of trusting a bad promise`` () =
    let sources ensures =
        [ source "Contract" contractModule
          source "Provider" ("""module Provider exposing (keep)
import Contract exposing (Contract)
keep : Int -> Int
keep n = n
promise : Contract
promise = Contract.for1 keep { requires = always True, ensures = \n result -> """ + ensures + " }")
          source "Relay" "module Relay exposing (keep)\nimport Provider\nkeep : Int -> Int\nkeep n = Provider.keep n"
          { source "Laws" "module Laws exposing (identity)\nimport Relay\nidentity : Int -> Bool\nidentity n = Relay.keep n == n" with Path = "checks/Laws.elm" } ]
    let checker = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value)
    for ensures, expected in [ "result == n", Checks.Verdict.Proved; "False", Checks.Verdict.Unknown; "result == n", Checks.Verdict.Proved ] do
        let report = checker.Run(lower (sources ensures))
        let law = report.Answers |> List.find (fun a -> a.Property.Name = "identity")
        Assert.True(law.Verdict = expected, Checks.text report)
        if expected = Checks.Verdict.Unknown then
            Assert.Contains("Provider.keep", law.Diagnostic.Found)
            Assert.Contains("promise", law.Diagnostic.Found)
        else Assert.Contains("proved contracts", law.Diagnostic.Found)

[<Fact>]
let ``argument rules guard requires before a predicate can inspect invalid data`` () =
    let modules = lower [ source "Contract" contractModule; source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"; source "Count" """module Count exposing (Count, keep)
import Rule exposing (Rule)
import Contract exposing (Contract)
type Count = Count Int
nonnegative : Rule Count
nonnegative (Count n) = n >= 0
value (Count n) = n
keep : Count -> Count
keep n = n
safe : Contract
safe = Contract.for1 keep { requires = \n -> 9223372036854775807 - value n >= 0, ensures = \_ _ -> True }
""" ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    Assert.Contains(report.Answers, fun a -> a.Property.Name = "keep/safe")
    Assert.All(report.Answers, fun a -> Assert.True(a.Verdict = Checks.Verdict.Proved, Checks.text report))

[<Fact>]
let ``contracts beside checks support all arities and check partial applications`` () =
    let modules = lower [
        source "Contract" contractModule
        source "Numbers" "module Numbers exposing (add, three, four, half)\nadd : Int -> Int -> Int\nadd a b = a\nthree : Int -> Int -> Int -> Int\nthree a b c = a\nfour : Int -> Int -> Int -> Int -> Int\nfour a b c d = a\nhalf : Int -> Int\nhalf = add 1"
        { source "Promises" """module Promises exposing (two, three, four)
import Contract exposing (Contract)
import Numbers
two : Contract
two = Contract.for2 Numbers.add { requires = \_ b -> b > 0, ensures = \a _ result -> result == a }
three : Contract
three = Contract.for3 Numbers.three { requires = \_ _ _ -> True, ensures = \a _ _ result -> result == a }
four : Contract
four = Contract.for4 Numbers.four { requires = \_ _ _ _ -> True, ensures = \a _ _ _ result -> result == a }
        """ with Path = "checks/Promises.elm" } ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    for name in [ "add/two"; "three/three"; "four/four" ] do
        Assert.Contains(report.Answers, fun a -> a.Property.Name = name && a.Verdict = Checks.Verdict.Proved)
    Assert.Contains(report.Answers, fun a -> a.Property.Name.StartsWith("half/requires/two") && a.Verdict = Checks.Verdict.Refuted)

[<Fact>]
let ``function results range over exactly the type rules rather than invalid generators`` () =
    let modules = lower [
        source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"
        source "Count" "module Count exposing (Count, value)\nimport Rule exposing (Rule)\ntype Count = Count Int\nnonnegative : Rule Count\nnonnegative (Count n) = n >= 0\nvalue (Count n) = n"
        { source "Laws" "module Laws exposing (p)\nimport Count exposing (Count)\np : (Int -> Count) -> Int -> Bool\np f n = Count.value (f n) >= 0" with Path = "checks/Laws.elm" } ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    let answer = report.Answers |> List.find (fun a -> a.Property.Name = "p")
    Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)

[<Fact>]
let ``function generator outputs that fault a type predicate are discarded not program failures`` () =
    let modules = lower [
        source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"
        source "Count" "module Count exposing (Count, value)\nimport Rule exposing (Rule)\ntype Count = Count Int\nnonnegative : Rule Count\nnonnegative (Count n) = 9223372036854775807 - n >= 0\nvalue (Count n) = n"
        { source "Laws" "module Laws exposing (p)\nimport Count exposing (Count)\np : (Int -> Count) -> Int -> Bool\np f n = Count.value (f n) >= 0" with Path = "checks/Laws.elm" } ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    let answer = report.Answers |> List.find (fun a -> a.Property.Name = "p")
    Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)

[<Fact>]
let ``a fault is not an inhabitation witness for a function result type`` () =
    let modules = lower [
        source "Rule" "module Rule exposing (Rule)\ntype alias Rule a = a -> Bool"
        source "Count" "module Count exposing (Count, value)\nimport Rule exposing (Rule)\ntype Count = Count Int\nvalid : Rule Count\nvalid _ = 9223372036854775807 + 1 > 0\nvalue (Count n) = n"
        { source "Laws" "module Laws exposing (p)\nimport Count exposing (Count)\np : (Int -> Count) -> Int -> Bool\np f n = Count.value (f n) >= 0" with Path = "checks/Laws.elm" } ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    Assert.DoesNotContain(report.Answers, fun a -> a.Verdict = Checks.Verdict.Proved)
    Assert.Contains(report.Answers, fun a -> a.Diagnostic.Found.Contains("consistency"))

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
