module Termacy.Elm.Tests.RulesTests

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.GenerateTests
open Xunit

let private checker () = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value)
let private contracts text = lower [ source "Counter" ("module Counter exposing (increment)\n" + text) ]
let private check text = (checker ()).Run(contracts text)

[<Fact>]
let ``values can promise results and requires-only functions expose no synthetic answers`` () =
    let valueReport = check "increment : Int\nincrement =\n    ensures result == 3\n    3"
    let value = Assert.Single valueReport.Answers
    Assert.Equal("increment/ensures1", value.Property.Name)
    Assert.True(value.Verdict = Checks.Verdict.Proved, Checks.text valueReport)
    let report = check "increment : Int -> Int\nincrement number =\n    requires number > 0\n    number\ncaller : Int -> Int\ncaller number = increment number"
    let answer = Assert.Single report.Answers
    Assert.Equal("caller/requires1 of Counter.increment", answer.Property.Name)
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)

[<Fact>]
let ``source conditions check ensures under requires and retain overflow`` () =
    for condition, expected in [ "result > number", Checks.Verdict.Proved; "result == number", Checks.Verdict.Refuted ] do
        let report = check ("increment : Int -> Int\nincrement number =\n    requires number < 9223372036854775807\n    ensures " + condition + "\n    number + 1")
        let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "increment/ensures1")
        Assert.True(answer.Verdict = expected, Checks.text report)
    let report = check "increment : Int -> Int\nincrement number =\n    ensures True\n    number + 1"
    Assert.Contains(report.Answers, fun answer -> answer.Property.Name = "increment/ensures1" && answer.Verdict = Checks.Verdict.Refuted && answer.Diagnostic.Found.Contains "F001")

[<Fact>]
let ``every project call meets requires at its branch including private and escaped uses`` () =
    let report = check """increment : Int -> Int
increment number =
    requires number > 0
    ensures result == number
    number
bad : Int -> Int
bad number = increment number
good : Int -> Int
good number = if number > 0 then increment number else 0
escaped : Int -> Int
escaped = increment
partial : Int -> Int
partial = (\function -> function) increment
"""
    for name, expected in [ "bad", Checks.Verdict.Refuted; "good", Checks.Verdict.Proved; "escaped", Checks.Verdict.Refuted; "partial", Checks.Verdict.Refuted ] do
        let answers = report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith(name + "/requires1 of Counter.increment"))
        Assert.NotEmpty answers
        for answer in answers do
            Assert.True(answer.Verdict = expected, Checks.text report)
            if expected = Checks.Verdict.Refuted then
                Assert.True(answer.Counterexample.IsSome, Checks.text report)
                Assert.Contains("compiled", answer.Diagnostic.Found)

[<Fact>]
let ``condition and body calls use their source caller and source order`` () =
    let report = check "increment : Int -> Int\nincrement number =\n    requires number > 0\n    ensures result == number\n    number\ncaller : Int -> Int\ncaller number =\n    requires number > 0\n    ensures increment number == result\n    increment number"
    let calls = report.Answers |> List.filter (fun answer -> answer.Property.Name.Contains " of ")
    Assert.Equal<string list>([ "caller/requires1 of Counter.increment"; "caller/requires2 of Counter.increment" ], calls |> List.map _.Property.Name |> List.sort)
    Assert.All(calls, fun answer -> Assert.Equal(Checks.Verdict.Proved, answer.Verdict))

[<Fact>]
let ``cross module requires retain provider source places without mixing site tables`` () =
    let padding = [ for index in 1..40 -> $"padding{index} = {index}\n" ] |> String.concat ""
    let provider = source "Provider" ("module Provider exposing (keep)\n" + padding + "keep : Int -> Int\nkeep number =\n    requires number > 0\n    ensures result == number\n    number")
    let caller = source "Caller" "module Caller exposing (bad, good)\nimport Provider\nbad : Int -> Int\nbad number = Provider.keep number\ngood : Int -> Int\ngood number = if number > 0 then Provider.keep number else 0"
    let report = (checker ()).Run(lower [ provider; caller ])
    let bad = report.Answers |> List.find (fun answer -> answer.Property.Name = "bad/requires1 of Provider.keep")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)
    Assert.Equal(provider.Path, bad.Diagnostic.Path)
    Assert.Contains("number > 0", bad.Diagnostic.Found)
    Assert.Contains(report.Answers, fun answer -> answer.Property.Name = "good/requires1 of Provider.keep" && answer.Verdict = Checks.Verdict.Proved)

[<Fact>]
let ``contract predicates must be safe and jointly satisfiable`` () =
    for condition, expected in [ "False", "satisf"; "number + 1 > number", "fault" ] do
        let report = check ("increment : Int -> Int\nincrement number =\n    requires " + condition + "\n    ensures True\n    number")
        Assert.NotEmpty report.Answers
        Assert.DoesNotContain(report.Answers, fun answer -> answer.Verdict = Checks.Verdict.Proved)
        Assert.Contains(report.Answers, fun answer -> answer.Diagnostic.Found.Contains expected)
    let report = check "increment : Int -> Int\nincrement number =\n    requires number > 0\n    requires number < 0\n    ensures result == number\n    number"
    Assert.DoesNotContain(report.Answers, fun answer -> answer.Verdict = Checks.Verdict.Proved)
    Assert.Contains(report.Answers, fun answer -> answer.Diagnostic.Found.Contains "satisf")

[<Fact>]
let ``conditions in computed local functions give actionable errors`` () =
    let source = "increment number =\n    let\n        local argument =\n            requires argument > 0\n            argument\n    in\n    local number"
    match Parser.parseModule source with
    | Error errors -> Assert.Contains(errors, fun error -> error.Expected.Contains "top-level" && error.Hint.Contains "local")
    | Ok _ -> failwith "Accepted conditions on a local function"

[<Fact>]
let ``rules of contracted results assume requires while calls still have obligations`` () =
    let modules = lower [ source "Amount" """module Amount exposing (Amount, make)
type Amount = Amount Int
invariant (Amount number) -> number >= 0
make : Int -> Amount
make number =
    requires number >= 0
    ensures True
    Amount number
""" ]
    let report = (checker ()).Run modules
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "make/Amount.invariant1")
    Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)

[<Fact>]
let ``contract callers name the current transitive prerequisite instead of trusting a bad promise`` () =
    let sources condition =
        [ source "Provider" ("module Provider exposing (keep)\nkeep : Int -> Int\nkeep number =\n    ensures " + condition + "\n    number")
          source "Relay" "module Relay exposing (keep)\nimport Provider\nkeep : Int -> Int\nkeep number = Provider.keep number"
          { source "Laws" "module Laws exposing (identity)\nimport Relay\nidentity : Int -> Bool\nidentity number = Relay.keep number == number" with Path = "checks/Laws.elm" } ]
    let resident = checker ()
    for condition, expected in [ "result == number", Checks.Verdict.Proved; "False", Checks.Verdict.Unknown; "result == number", Checks.Verdict.Proved ] do
        let report = resident.Run(lower (sources condition))
        let law = report.Answers |> List.find (fun answer -> answer.Property.Name = "identity")
        Assert.True(law.Verdict = expected, Checks.text report)
        if expected = Checks.Verdict.Unknown then
            Assert.Contains("Provider.keep", law.Diagnostic.Found)
            Assert.Contains("ensures1", law.Diagnostic.Found)
        else Assert.Contains("proved contracts", law.Diagnostic.Found)

[<Fact>]
let ``argument rules guard requires before a predicate can inspect invalid data`` () =
    let modules = lower [ source "Count" """module Count exposing (Count, keep)
type Count = Count Int
invariant (Count number) -> number >= 0
value (Count number) = number
keep : Count -> Count
keep count =
    requires 9223372036854775807 - value count >= 0
    ensures True
    count
""" ]
    let report = (checker ()).Run modules
    Assert.Contains(report.Answers, fun answer -> answer.Property.Name = "keep/ensures1")
    Assert.All(report.Answers, fun answer -> Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report))

[<Fact>]
let ``source conditions support all arities and check partial applications`` () =
    let modules = lower [ source "Numbers" """module Numbers exposing (add, three, four, half)
add : Int -> Int -> Int
add first second =
    requires second > 0
    ensures result == first
    first
three : Int -> Int -> Int -> Int
three first second third =
    ensures result == first
    first
four : Int -> Int -> Int -> Int -> Int
four first second third fourth =
    ensures result == first
    first
half : Int -> Int
half = add 1
""" ]
    let report = (checker ()).Run modules
    for name in [ "add/ensures1"; "three/ensures1"; "four/ensures1" ] do
        Assert.Contains(report.Answers, fun answer -> answer.Property.Name = name && answer.Verdict = Checks.Verdict.Proved)
    Assert.Contains(report.Answers, fun answer -> answer.Property.Name.StartsWith("half/requires1 of Numbers.add") && answer.Verdict = Checks.Verdict.Refuted)

let private count guard = source "Count" ("module Count exposing (Count, value)\ntype Count = Count Int\ninvariant (Count number) -> " + guard + "\nvalue (Count number) = number")
let private functionLaw = { source "Laws" "module Laws exposing (property)\nimport Count exposing (Count)\nproperty : (Int -> Count) -> Int -> Bool\nproperty function number = Count.value (function number) >= 0" with Path = "checks/Laws.elm" }

[<Fact>]
let ``function results range over exactly the type rules rather than invalid generators`` () =
    let report = (checker ()).Run(lower [ count "number >= 0"; functionLaw ])
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "property")
    Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)

[<Fact>]
let ``function generator outputs that fault a type predicate are discarded not program failures`` () =
    let report = (checker ()).Run(lower [ count "9223372036854775807 - number >= 0"; functionLaw ])
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "property")
    Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)

[<Fact>]
let ``a fault is not an inhabitation witness for a function result type`` () =
    let report = (checker ()).Run(lower [ count "9223372036854775807 + 1 > 0"; functionLaw ])
    Assert.DoesNotContain(report.Answers, fun answer -> answer.Verdict = Checks.Verdict.Proved)
    Assert.Contains(report.Answers, fun answer -> answer.Diagnostic.Found.Contains "consistency")

let private run text = (checker ()).Run(lower [ source "Account" ("module Account exposing (Account, open, good, bad, wrap)\n" + text) ])

[<Fact>]
let ``invariants discover every condition and prove each result obligation`` () =
    let report = run """type Account = Account Int
invariant (Account number) -> number >= 0
invariant (Account number) -> number <= 100
helper : Account -> Bool
helper _ = True
open : Account
open = Account 0
good : Account -> Account
good account = account
bad : Account -> Account
bad _ = Account (-1)
wrap : Account -> Maybe (Account, { value : Account })
wrap account = Just (account, { value = account })
"""
    Assert.True(report.Answers.Length >= 8, Checks.text report)
    Assert.DoesNotContain(report.Answers, fun answer -> answer.Property.Name.Contains "helper")
    for name in [ "open"; "good"; "wrap" ] do
        let answers = report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith(name + "/"))
        Assert.Equal(2, answers.Length)
        for answer in answers do Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)
    let bad = report.Answers |> List.find (fun answer -> answer.Property.Name = "bad/Account.invariant1")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)
    Assert.True(bad.Counterexample.IsSome)

[<Fact>]
let ``caller proofs follow provider validity and only reuse current answers`` () =
    let sources value =
        [ source "Box" ("module Box exposing (Box, make)\ntype Box = Box Int\ninvariant (Box number) -> number >= 0\nmake : Int -> Box\nmake _ = Box " + value)
          source "Client" "module Client exposing (relay)\nimport Box exposing (Box)\nrelay : Int -> Box\nrelay number = Box.make number" ]
    let resident = checker ()
    let relay (report: Checks.Report) = report.Answers |> List.find (fun answer -> answer.Property.Name = "relay/Box.invariant1")
    let first = resident.Run(lower (sources "1"))
    Assert.True((relay first).Verdict = Checks.Verdict.Proved, Checks.text first)
    let second = resident.Run(lower (sources "(-1)"))
    Assert.Equal(Checks.Verdict.Refuted, (second.Answers |> List.find (fun answer -> answer.Property.Name = "make/Box.invariant1")).Verdict)
    Assert.Equal(Checks.Verdict.Refuted, (relay second).Verdict)
    Assert.True((relay second).Counterexample.IsSome)
    let third = resident.Run(lower (sources "1"))
    Assert.Equal(Checks.Verdict.Proved, (relay third).Verdict)
    let unchanged = resident.Run(lower (sources "1"))
    Assert.Equal(Checks.Verdict.Proved, (relay unchanged).Verdict)
    Assert.True(unchanged.Reused > 0)

[<Fact>]
let ``several ruled types do not invent unrelated result obligations`` () =
    let modules = lower [ source "Types" "module Types exposing (First, Second, first, second)\ntype First = First Int\ninvariant (First number) -> number >= 0\ntype Second = Second Bool\ninvariant (Second flag) -> flag\nfirst : First\nfirst = First 1\nsecond : Second\nsecond = Second True" ]
    let report = (checker ()).Run modules
    Assert.Equal<string list>([ "first/First.invariant1"; "second/Second.invariant1" ], report.Answers |> List.map _.Property.Name)

[<Fact>]
let ``contradictory rules cannot vacuously prove any producer`` () =
    let report = run "type Account = Account Int\ninvariant (Account number) -> number > 0\ninvariant (Account number) -> number < 0\nopen = Account 0\ngood account = account\nbad account = account\nwrap account = account"
    Assert.NotEmpty report.Answers
    Assert.DoesNotContain(report.Answers, fun answer -> answer.Verdict = Checks.Verdict.Proved)
    Assert.Contains(report.Answers, fun answer -> answer.Diagnostic.Found.Contains "contradict")

[<Fact>]
let ``the same predicates validate incoming data and bounded step examples check`` () =
    let root = System.IO.Path.GetFullPath(System.IO.Path.Combine(__SOURCE_DIRECTORY__, "../../examples/rules"))
    let files = [ "src/Validation.elm"; "src/Account.elm"; "src/Step.elm"; "checks/Steps.elm" ] |> List.map (fun path ->
        let text = System.IO.File.ReadAllText(System.IO.Path.Combine(root, path))
        { source (System.IO.Path.GetFileNameWithoutExtension path) text with Path = path })
    let report = (checker ()).Run(lower files)
    let incoming = report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith "fromInt/")
    Assert.Equal(2, incoming.Length)
    for answer in incoming do Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)
    for name in [ "closedStaysClosed"; "counterRises"; "conserved"; "consistent"; "idsStayKnown"; "requestsMatch" ] do
        let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = name)
        Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
        Assert.True(answer.Diagnostic.Found.Contains "bounded", Checks.text report)

[<Fact>]
let ``rules on transparent or foreign declared types are explicit errors`` () =
    let text = "module Public exposing (Thing(..))\ntype Thing = Thing Int\ninvariant _ -> True\nvalue = Thing 0"
    let tree = match Parser.parseModule text with Ok tree -> tree | Error errors -> failwithf "%A" errors
    let context = CheckingFixtures.application [] text
    let report = Checker.checkModule context tree
    Assert.Contains(report.Diagnostics, fun diagnostic -> diagnostic.Expected.Contains "opaque" && diagnostic.Hint.Contains "opaque")

[<Fact>]
let ``application Contract and Rule types have no proof meaning`` () =
    let modules = lower [ source "Ordinary" "module Ordinary exposing (Contract(..), Rule, contract, rule)\ntype Contract = Contract\ntype alias Rule value = value -> Bool\ncontract : Contract\ncontract = Contract\nrule : Rule Int\nrule _ = False" ]
    Assert.Empty((checker ()).Run(modules).Answers)
