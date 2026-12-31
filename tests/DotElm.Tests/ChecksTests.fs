module DotElm.Tests.ChecksTests

open System
open System.IO
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit

let private property text = {
    source "Properties" ("module Properties exposing (..)\n" + text) with
        Path = "checks/Properties.elm"
}

[<Fact>]
let ``commented conditions give one notice per file and are never checked`` () =
    let sources = [
        source
            "Ordinary"
            "module Ordinary exposing (identity)\nidentity : Int -> Int\nidentity number =\n--@     requires False\n--@     ensures False\n    number\n"
    ]
    let report = Proofs.run sources
    Assert.Empty report.Answers
    let notices = Everything.notices own sources
    Assert.Contains(notices, fun notice -> notice.Contains "not being checked")
    Assert.Contains(notices, fun notice -> notice.Contains "convert --from-comments")
    Assert.Equal(1, notices.Length)
    Assert.Empty(Everything.notices own [ source "Text" "module Text exposing (..)\nvalue = \"--@ requires False\"\n" ])

[<Fact>]
let ``after an edit the notices are those of all files as they are now`` () =
    let plain name = source name $"module {name} exposing (one)\n\none : Int\none =\n    1\n"
    let noticed name lines =
        source name $"module {name} exposing (one)\n{lines}\none : Int -> Int\none n =\n--@     requires False\n    n\n"
    use checker =
        new Everything.Checker("/nowhere", own, [], DotElm.Programs.Surroundings.ofPairs [], isAskedAgain = true)
    for sources in
        [
            [ plain "Alone"; noticed "Shelf" ""; noticed "ShelfTwo" "" ]
            // Another line, one more, one less, another order, and one that is right now.
            [ plain "Alone"; noticed "Shelf" "\n\n"; noticed "ShelfTwo" "" ]
            [ noticed "Alone" ""; noticed "Shelf" "\n\n"; noticed "ShelfTwo" "" ]
            [ noticed "ShelfTwo" ""; noticed "Alone" "" ]
            [ plain "ShelfTwo"; noticed "Alone" "" ]
        ] do
        let expected = Everything.notices own sources
        Assert.NotEmpty expected
        Assert.Equal<string list>(expected, checker.Notices sources)
        Assert.Equal<string list>(expected, checker.Notices sources)

[<Theory>]
[<InlineData("True", "Proved")>]
[<InlineData("False", "Refuted")>]
let ``texts that a proof cannot look into do not count as large inputs`` onEqual expected =
    let text =
        "type Step = Begin String String String | Work String String String | Stop String String String\n"
        + "kind : Step -> Int\n"
        + "kind step =\n    case step of\n        Begin _ _ _ -> 1\n        Work _ _ _ -> 2\n        Stop _ _ _ -> 3\n"
        + "same : Step -> Step -> Bool\n"
        + $"same a b = if kind a == kind b then {onEqual} else True\n"
    let report = Proofs.run [ property text ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "same")
    Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

/// A list inside another type is every list, not those of up to three items: what looks past its first item is unknown.
[<Theory>]
[<InlineData("isDone (step job) || not (isDone job)", "Proved")>]
[<InlineData("isDone job || not (isDone (step job))", "Refuted")>]
[<InlineData("fits job (doing job)", "Proved")>]
[<InlineData("fits (step job) (doing job)", "Refuted")>]
[<InlineData("isDone (step (step (step (step (step job))))) || long job", "Unknown")>]
[<InlineData("not (long job)", "Unknown")>]
let ``a check on a list inside a type is proved by cases or not at all`` claim expected =
    let text =
        "type Job = Waiting (List Int) | Running Int (List Int) | Done\n"
        + "isDone : Job -> Bool\nisDone job =\n    case job of\n        Done -> True\n        _ -> False\n"
        + "step : Job -> Job\nstep job =\n    case job of\n        Waiting items -> next items\n"
        + "        Running _ items -> next items\n        Done -> Done\n"
        + "next : List Int -> Job\nnext items =\n    case items of\n        [] -> Done\n"
        + "        first :: rest -> Running first rest\n"
        + "type Act = Rest | Handle Int | Begin\n"
        + "doing : Job -> Maybe Act\ndoing job =\n    case job of\n        Waiting _ -> Just Begin\n"
        + "        Running item _ -> Just (Handle item)\n        Done -> Nothing\n"
        + "suits : Job -> Act -> Bool\n"
        + "suits job act =\n    case ( job, act ) of\n        ( Waiting _, Begin ) -> True\n"
        + "        ( Running item _, Handle other ) -> item == other\n        _ -> False\n"
        + "fits : Job -> Maybe Act -> Bool\nfits job act =\n    case act of\n        Just some -> suits job some\n"
        + "        Nothing -> isDone job\n"
        + "long : Job -> Bool\n"
        + "long job =\n    case job of\n        Waiting (_ :: _ :: _ :: _ :: _) -> True\n        _ -> False\n"
        + $"claim : Job -> Bool\nclaim job = {claim}\n"
    let report = Proofs.run [ property text ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "claim")
    Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

/// Each step gives a list of actions with a length of its own, which the rule walks over.
[<Theory>]
[<InlineData("", "", "Proved")>]
[<InlineData("( state, [ Answer question (Refused DeviceBusy) ] )", "( state, [] )", "Refuted")>]
[<InlineData("( Idle, [ LetGo question \"the sensor was too slow\" ] )", "( Idle, [] )", "Refuted")>]
[<InlineData("( state, [] )\n\n\nhungUp", "( Idle, [] )\n\n\nhungUp", "Refuted")>]
let ``a state machine that forgets nobody is proved, and one that does is refuted`` (part: string) instead expected =
    let folder = Path.Combine(__SOURCE_DIRECTORY__, "../../examples/protocol")
    let read (path: string) = File.ReadAllText(Path.Combine(folder, path))
    let gateway = read "src/Gateway.elm"
    Assert.Contains(part, gateway)
    let sources = [
        moduleOf (read "src/Wire.elm")
        moduleOf (read "src/Modbus/Reply.elm")
        moduleOf (read "src/Modbus/ReadHoldingRegisters.elm")
        moduleOf (if part = "" then gateway else gateway.Replace(part, instead))
        { moduleOf (read "checks/GatewayChecks.elm") with Path = "checks/GatewayChecks.elm" }
    ]
    let report = Proofs.run sources
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "everyQuestionEndsOnce")
    Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

let private duplicates (change: string -> string) =
    let folder = Path.Combine(__SOURCE_DIRECTORY__, "../../examples/duplicates")
    Proofs.run [
        for path in
            [
                "src/Table.elm"
                "src/Duplicates.elm"
                "src/Positions.elm"
                "src/Pigeonhole.elm"
                "checks/DuplicatesChecks.elm"
            ] do
            { moduleOf (change (File.ReadAllText(Path.Combine(folder, path)))) with Path = path }
    ]

/// Its README says so of every rule.
[<Fact>]
let ``the example that finds duplicates is proved`` () =
    let report = duplicates id
    Assert.Contains(report.Answers, fun answer -> answer.Property.Name = "hasDuplicate/ensures1")
    Assert.All(
        report.Answers,
        fun answer -> Assert.True((answer.Verdict = Checks.Verdict.Proved), answer.Diagnostic.Found)
    )

/// The first is the mistake that its README shows.
[<Theory>]
[<InlineData("isWithin 65536) values then", "isWithin 65700) values then", "hasDuplicate/requires1")>]
[<InlineData("searchList (value :: before) later", "searchList before later", "searchList/ensures1")>]
let ``a mistake in the example that finds duplicates is refuted`` (right: string) (wrong: string) rule =
    let report = duplicates (fun text -> if text.Contains right then text.Replace(right, wrong) else text)
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name.StartsWith(rule: string))
    Assert.True((answer.Verdict = Checks.Verdict.Refuted), answer.Diagnostic.Found)

[<Fact>]
let ``source conditions supply proof obligations with condition names and text`` () =
    let report =
        Proofs.run [
            source
                "Account"
                "module Account exposing (Account, make)\ntype Account =\n    \
                 invariant (Account amount) -> amount >= 0\n    | Account Int\nmake : Int -> Account\n\
                 make amount =\n    requires amount >= 0\n    ensures result == Account amount\n    \
                 Account amount\n"
        ]
    Assert.Contains(
        report.Answers,
        fun answer -> answer.Property.Name = "make/ensures1" && answer.Verdict = Checks.Verdict.Proved
    )
    Assert.Contains(
        report.Answers,
        fun answer -> answer.Property.Name = "make/Account.invariant1" && answer.Verdict = Checks.Verdict.Proved
    )
    Assert.Contains(report.Answers, fun answer -> answer.Diagnostic.Found.Contains "result == Account amount")

[<Fact>]
let ``overflow refutes a property only after compiled replay`` () =
    let report = Proofs.run [ property "safe : Int -> Bool\nsafe n = n + 1 > n" ]
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Contains("9223372036854775807", answer.Counterexample.Value)
    Assert.Contains("F001", answer.Diagnostic.Found)

[<Fact>]
let ``a guarded increment is proved over all signed 64 bit inputs`` () =
    let report =
        Proofs.run [ property "safe : Int -> Bool\nsafe n = if n < 9223372036854775807 then n + 1 > n else True" ]
    let answer = Assert.Single report.Answers
    Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)
    Assert.Contains("64-bit", answer.Diagnostic.Found)

[<Fact>]
let ``records and custom types express a one step invariant`` () =
    let report =
        Proofs.run [
            property
                """type Mode = Off | On
step : Mode -> { enabled : Bool } -> { enabled : Bool }
step mode state = case mode of
    Off -> { state | enabled = False }
    On -> { state | enabled = True }
preserves : Mode -> { enabled : Bool } -> Bool
preserves mode state = (step mode state).enabled == (mode == On)
"""
        ]
    let answer = Assert.Single report.Answers
    Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

[<Fact>]
let ``a src update returning an opaque command is provable and commands equal only themselves`` () =
    let src =
        source
            "Counter"
            ("module Counter exposing (Model(..), Msg(..), init, update)\n\n"
             + "import Platform.Cmd exposing (Cmd)\n\n"
             + "type Model = Model Int\n"
             + "type Msg = Increment | Decrement | Noop\n\n"
             + "init : Model\ninit = Model 0\n\n"
             + "update : Msg -> Model -> ( Model, Cmd Msg )\n"
             + "update msg model =\n"
             + "    case msg of\n"
             + "        Increment -> ( model, Cmd.none )\n"
             + "        Decrement -> ( model, Cmd.none )\n"
             + "        Noop -> ( model, Cmd.none )\n")
    let checks = {
        source
            "CounterChecks"
            ("module CounterChecks exposing (step, commandSelf)\n\n"
             + "import Counter exposing (Model(..), Msg(..), update)\n\n"
             + "next : Msg -> Model -> Model\nnext msg model = Tuple.first (update msg model)\n\n"
             + "step : Msg -> Model -> Bool\nstep msg model = next msg model == model\n\n"
             + "commandSelf : Msg -> Model -> Bool\ncommandSelf msg model =\n"
             + "    let\n"
             + "        ( _, cmd ) = update msg model\n"
             + "    in\n"
             + "    cmd == cmd\n") with
            Path = "checks/CounterChecks.elm"
    }
    let report = Proofs.run [ src; checks ]
    Assert.Equal(2, report.Answers.Length)
    for name in [ "step"; "commandSelf" ] do
        let answer = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

[<Fact>]
let ``opaque effects equal themselves and only themselves`` () =
    let report =
        Proofs.run [
            property
                """import Platform.Cmd exposing (Cmd)
same = Cmd.none == Cmd.none
distinct = Cmd.none /= Cmd.none
"""
        ]
    Assert.Equal(2, report.Answers.Length)
    let same = report.Answers |> List.find (fun a -> a.Property.Name = "same")
    let distinct = report.Answers |> List.find (fun a -> a.Property.Name = "distinct")
    Assert.True(same.Verdict = Checks.Verdict.Proved, same.Diagnostic.Found)
    Assert.True(distinct.Verdict = Checks.Verdict.Refuted, distinct.Diagnostic.Found)

[<Theory>]
[<InlineData("p : Maybe Int -> Bool\np value = case value of\n    Just n -> n == n\n    Nothing -> True",
             "Proved",
             "64-bit")>]
[<InlineData("p : Result Bool Int -> Bool\np value = case value of\n    Ok n -> n == n\n    Err b -> b == b",
             "Proved",
             "constructors")>]
[<InlineData("p : List Int -> Bool\np xs = case xs of\n    [] -> True\n    a :: rest -> a == a", "Proved", "any size")>]
[<InlineData("p : Float -> Bool\np x = x == x", "Unknown", "recursive inputs")>]
[<InlineData("again n = again n\np : Int -> Bool\np n = again n == n", "Unknown", "recursion")>]
let ``data is complete and unsupported dependencies remain unknown`` text expected reason =
    let report = Proofs.run [ property text ]
    let answer = Assert.Single report.Answers
    Assert.Equal(expected, answer.Verdict.ToString())
    Assert.Contains(reason, answer.Diagnostic.Found)

[<Fact>]
let ``a rule that reaches code that is still to be written fails`` () =
    let report = Proofs.run [ property "p : Int -> Bool\np n = Debug.todo \"later\"" ]
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Contains("later", answer.Diagnostic.Found)

[<Fact>]
let ``shrinking replays a smaller false argument`` () =
    let report = Proofs.run [ property "p : Int -> Bool\np n = n == 0" ]
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Equal(Some "1", answer.Counterexample)
    Assert.Contains("returned False", answer.Diagnostic.Found)

[<Fact>]
let ``answers survive unrelated changes but not a changed dependency`` () =
    let known = Proofs.known ()
    let a = property "import Other\np : Int -> Bool\np n = Other.f n < 3"
    let b body = source "Other" ("module Other exposing (f)\nf : Int -> Int\nf n = " + body)
    let check sources = Proofs.runWith known own sources
    let first = [ a; b "modBy 3 n" ]
    Assert.Equal(Checks.Verdict.Proved, (check first).Answers.Head.Verdict)
    // It counts the questions that the solver did not have to answer again.
    let reused = (check first).Reused
    Assert.True(reused > 0)
    let unrelated = [ a; b "modBy 3 n"; source "Unrelated" "module Unrelated exposing (x)\nx = 1" ]
    Assert.Equal(reused, (check unrelated).Reused)
    let changed = check [ a; b "modBy 4 n" ]
    Assert.Equal(0, changed.Reused)
    Assert.Equal(Checks.Verdict.Refuted, changed.Answers.Head.Verdict)

[<Fact>]
let ``bounded multiplication preserves checked intermediate results`` () =
    let report = Proofs.run [ property "p : Int -> Bool\np n = if n >= -100 && n <= 100 then n * 2 == n + n else True" ]
    let answer = Assert.Single report.Answers
    Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

[<Fact>]
let ``a fault in an eager property is replayed without poisoning other checks`` () =
    let report = Proofs.run [ property "good = True\nbad = 9223372036854775807 + 1 == 0" ]
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "good")
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "bad")
    Assert.True(good.Verdict = Checks.Verdict.Proved, good.Diagnostic.Found)
    Assert.True(bad.Verdict = Checks.Verdict.Refuted, bad.Diagnostic.Found)
    Assert.Contains("F001", bad.Diagnostic.Found)

[<Fact>]
let ``unknown diagnostics have stable complete text and structured locations`` () =
    let report = Proofs.run [ property "p : a -> Bool\np x = x == x" ]
    Assert.Equal(
        "checks/Properties.elm:3:1: Q006: expected p returns True without a fault for all its arguments; "
        + "found not checked: checking every possible argument type of this polymorphic function is not supported; "
        + "give the function a concrete annotation to check one type. "
        + "No case was tried that it is about, so also write a test of what it says.\n",
        Checks.text report
    )
    use json = System.Text.Json.JsonDocument.Parse(Checks.json (fun _ _ -> None) report)
    let diagnostic = json.RootElement.GetProperty("diagnostics")[0]
    Assert.Equal(3, diagnostic.GetProperty("range").GetProperty("start").GetProperty("line").GetInt32())
    Assert.Equal("Q006", diagnostic.GetProperty("code").GetString())

[<Fact>]
let ``unused eager foreign code never runs during a pure check`` () =
    let report = Proofs.run [ property "ignored = Debug.todo \"must not run\" + 1\np : Int -> Bool\np n = n == n" ]
    Assert.True(report.Answers.Head.Verdict = Checks.Verdict.Proved, report.Answers.Head.Diagnostic.Found)

[<Fact>]
let ``two Int inputs use all bits and preserve strict argument faults`` () =
    let report =
        Proofs.run [
            property
                """good : Int -> Int -> Bool
good a b = a == b || a < b || a > b
strict : Int -> Bool
strict n = always True (n + 1)
"""
        ]
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "good")
    let strict = report.Answers |> List.find (fun a -> a.Property.Name = "strict")
    Assert.True(good.Verdict = Checks.Verdict.Proved, good.Diagnostic.Found)
    Assert.True(strict.Verdict = Checks.Verdict.Refuted, strict.Diagnostic.Found)

[<Fact>]
let ``base and one step preservation establish a finite state machine invariant`` () =
    let report =
        Proofs.run [
            property
                """type State = Idle | Active { count : Int }
type Input = Stop | Tick
valid : State -> Bool
valid state = case state of
    Idle -> True
    Active record -> record.count >= 0 && record.count <= 10
step : Input -> State -> State
step input state = case input of
    Stop -> Idle
    Tick -> case state of
        Idle -> Active { count = 0 }
        Active record -> if record.count < 10 then Active { count = record.count + 1 } else Idle
base = valid Idle
preserved : Input -> State -> Bool
preserved input state = if valid state then valid (step input state) else True
"""
        ]
    Assert.Equal(3, report.Answers.Length)
    // valid itself is exposed, so it is also checked over all states and correctly refuted.
    let valid = report.Answers |> List.find (fun a -> a.Property.Name = "valid")
    Assert.True(valid.Verdict = Checks.Verdict.Refuted, Checks.text report)
    for name in [ "base"; "preserved" ] do
        let answer = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

[<Fact>]
let ``a changed type provider invalidates an answer without a value dependency`` () =
    let known = Proofs.known ()
    let law = property "import Types exposing (Foo(..))\np : Foo -> Bool\np value = value == A"
    let types cases = source "Types" ("module Types exposing (Foo(..))\ntype Foo = " + cases)
    let first = Proofs.runWith known own [ law; types "A" ]
    Assert.Equal(Checks.Verdict.Proved, first.Answers.Head.Verdict)
    let changed = Proofs.runWith known own [ law; types "A | B" ]
    Assert.Equal(0, changed.Reused)
    Assert.Equal(Checks.Verdict.Refuted, changed.Answers.Head.Verdict)
    Assert.Equal(Some "B", changed.Answers.Head.Counterexample)

[<Fact>]
let ``long calculations and constant inputs are proved without sampling`` () =
    let sources = [
        property (
            "identity : Int -> Int\nidentity number = number"
            + String.replicate 40 " + 0"
            + "\nvariable : Int -> Bool\nvariable number = identity number == identity number\n"
            + "constant : Bool\nconstant = identity 0 == identity 0\n"
        )
    ]
    let report = Proofs.run sources
    let variable = report.Answers |> List.find (fun answer -> answer.Property.Name = "variable")
    let constant = report.Answers |> List.find (fun answer -> answer.Property.Name = "constant")
    Assert.Equal(Checks.Verdict.Proved, variable.Verdict)
    Assert.True(constant.Verdict = Checks.Verdict.Proved, constant.Diagnostic.Found)
    Assert.Equal(0, constant.Samples)

[<Fact>]
let ``resident checked snapshots keep property answers across edits`` () =
    let known = Proofs.known ()
    let law = property "p : Int -> Bool\np n = modBy 3 n < 3"
    Assert.Equal(Checks.Verdict.Proved, (Proofs.runWith known own [ law ]).Answers.Head.Verdict)
    Assert.True((Proofs.runWith known own [ law ]).Reused > 0)
    let report = Proofs.runWith known own [ property "p : Int -> Bool\np n = modBy 4 n < 3" ]
    Assert.Equal(0, report.Reused)
    Assert.Equal(Checks.Verdict.Refuted, report.Answers.Head.Verdict)

let private gauge (name: string) body =
    source
        "Gauge"
        ($"module Gauge exposing (Gauge, make, bad, {name})\n"
         + $"type Gauge =\n    invariant (Gauge n) -> n >= 0\n    | Gauge Int\n"
         + "make : Int -> Maybe Gauge\nmake n =\n    if n >= 0 then Just (Gauge n) else Nothing\n"
         + "bad : Int -> Gauge\nbad n = Gauge n\n"
         + body)

/// A value made only by functions proved to keep the invariant keeps it, even when the rest of the function is not
/// modelled; a value from anywhere else (a passed-in function, a direct construction, an unproved maker) is never
/// proved this way.
[<Theory>]
[<InlineData("load : String -> Maybe Gauge\nload text = String.toInt text |> Maybe.andThen make\n", "load", true)>]
[<InlineData("given : (Int -> Gauge) -> String -> Maybe Gauge\ngiven f text = String.toInt text |> Maybe.map f\n",
             "given",
             false)>]
[<InlineData("built : String -> Maybe Gauge\nbuilt text = String.toInt text |> Maybe.map Gauge\n", "built", false)>]
[<InlineData("viaBad : String -> Maybe Gauge\nviaBad text = String.toInt text |> Maybe.map bad\n", "viaBad", false)>]
[<InlineData("again : String -> Maybe Gauge\n"
             + "again text = String.toInt text |> Maybe.andThen (\\n -> again (String.fromInt n))",
             "again",
             false)>]
let ``a type rule holds for values made only by functions proved to keep it``
    (body: string)
    (name: string)
    (proved: bool)
    =
    let report = Proofs.run [ gauge name body ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = name + "/Gauge.invariant1")
    Assert.True(
        (answer.Verdict = Checks.Verdict.Proved) = proved,
        sprintf "%A: %s" answer.Verdict answer.Diagnostic.Found
    )
    let maker = report.Answers |> List.find (fun answer -> answer.Property.Name = "make/Gauge.invariant1")
    Assert.Equal(Checks.Verdict.Proved, maker.Verdict)

/// Elm's `//` as the runtime runs it: by 0 gives 0, the smallest Int by -1 faults, otherwise it truncates toward zero.
[<Theory>]
[<InlineData("p : Int -> Int -> Bool\np a b = if a >= 0 && b > 0 then a // b <= a else True", "Proved")>]
[<InlineData("p : Int -> Int -> Bool\np a b = a // b <= a", "Refuted")>]
[<InlineData("p : Int -> Bool\np a = a // (-1) /= 0 || a == 0", "Refuted")>]
let ``integer division is modelled exactly`` text expected =
    let report = Proofs.run [ property text ]
    let answer = Assert.Single report.Answers
    Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

/// A recursive function's own promise, assumed at its recursive calls on strictly smaller arguments, proves it by
/// induction; a call that is not smaller, a false base case, or a changed other argument never proves it.
[<Theory>]
[<InlineData("firstPositive", "firstPositive", "Proved")>]
[<InlineData("minimumOr", "minimumOr", "Proved")>]
[<InlineData("lowest", "lowest", "Proved")>]
[<InlineData("loop", "loop", "Unknown")>]
[<InlineData("firstPositiveFails", "firstPositive", "Refuted")>]
[<InlineData("shifted", "shifted", "Refuted")>]
[<InlineData("down", "down", "NotProved")>]
[<InlineData("countdown", "countdown", "Proved")>]
[<InlineData("zeroAt", "zeroAt", "NotProved")>]
[<InlineData("ping", "ping", "NotProved")>]
let ``a recursive function's own promise is proved by induction only over smaller arguments`` key name expected =
    let text = IO.File.ReadAllText(IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "recursion", key + ".elm"))
    let report = Proofs.run [ source "Recursive" text ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = name + "/ensures1")
    match expected with
    | "NotProved" -> Assert.True(answer.Verdict <> Checks.Verdict.Proved, answer.Diagnostic.Found)
    | expected -> Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

/// A check that looks only at the first level of a list holds for every list when its two cases hold; anything that
/// inspects or compares the rest is never proved this way.
[<Theory>]
[<InlineData("headConsistent", "Proved")>]
[<InlineData("short", "NotProved")>]
[<InlineData("restEmpty", "NotProved")>]
[<InlineData("firstPositive", "Refuted")>]
let ``a check over the first level of a list is proved by its cases`` name expected =
    let text = IO.File.ReadAllText(IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "cases", name + ".elm"))
    let report = Proofs.run [ { source "Properties" text with Path = "checks/Properties.elm" } ]
    let answer = Assert.Single report.Answers
    match expected with
    | "NotProved" -> Assert.True(answer.Verdict <> Checks.Verdict.Proved, answer.Diagnostic.Found)
    | expected -> Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

/// A count that may overflow stays unproved, and says why: the induction step breaks at `1 + depth parent`.
[<Fact>]
let ``a recursive count that may overflow says the induction step breaks`` () =
    let text = IO.File.ReadAllText(IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "recursion", "depth.elm"))
    let report = Proofs.run [ source "Recursive" text ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "depth/ensures1")
    Assert.NotEqual(Checks.Verdict.Proved, answer.Verdict)
    Assert.Contains("does not go through", answer.Diagnostic.Found)
    Assert.Contains("overflowing", answer.Diagnostic.Found)

/// A type rule kept by a recursive function is proved by induction over the tree, where a recursive predicate on a
/// part it cannot see is an unknown but consistent fact. A predicate counts as such a fact only when it can never
/// fault and its recursion only takes parts; anything else, a missing requires, or a rule the function breaks stays
/// unproved.
[<Theory>]
[<InlineData("positive", "Proved")>]
[<InlineData("unguarded", "Refuted")>]
[<InlineData("notSmaller", "NotProved")>]
[<InlineData("arithmetic", "NotProved")>]
[<InlineData("wrongRule", "Refuted")>]
[<InlineData("search", "NotProved")>]
let ``a tree rule kept by a recursive function is proved by induction over the tree`` name expected =
    let text = IO.File.ReadAllText(IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "trees", name + ".elm"))
    let report = Proofs.run [ source "Recursive" text ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "insert/Tree.invariant1")
    match expected with
    | "NotProved" -> Assert.True(answer.Verdict <> Checks.Verdict.Proved, answer.Diagnostic.Found)
    | expected -> Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

/// A search-tree rule needs facts about insert's result for every bound: proved checks such as insertBelow are used
/// as lemmas, and the answer names them. A missing lemma, a false one, or an insert that breaks the order leaves
/// the rule unproved; a false lemma is refuted and never used.
[<Theory>]
[<InlineData("Bst", "Both", "Proved")>]
[<InlineData("Bst", "OneSide", "NotProved")>]
[<InlineData("Bst", "Loose", "NotProved")>]
[<InlineData("Swapped", "Both", "NotProved")>]
let ``proved checks about a function are lemmas for its type rules`` tree lemmas expected =
    let read name = IO.File.ReadAllText(IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "lemmas", name + ".elm"))
    let checks = { source "Lemmas" (read lemmas) with Path = "checks/Lemmas.elm" }
    let report = Proofs.run [ source "Bst" (read tree); checks ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "insert/Tree.invariant1")
    match expected with
    | "NotProved" -> Assert.True(answer.Verdict <> Checks.Verdict.Proved, answer.Diagnostic.Found)
    | expected ->
        Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)
        // Induction over the function's own calls needs no lemmas, and says so by naming none.
        let isAlone =
            answer.Diagnostic.Found.StartsWith("proved: induction over the recursive calls", StringComparison.Ordinal)
        Assert.True(
            isAlone || answer.Diagnostic.Found.Contains "using the proved checks Lemmas.insertAbove, Lemmas.insertBelow",
            answer.Diagnostic.Found
        )
    if lemmas = "Loose" then
        let loose = report.Answers |> List.find (fun answer -> answer.Property.Name = "insertBelow")
        Assert.Equal(Checks.Verdict.Refuted, loose.Verdict)

/// An unproved rule of a recursive function suggests the lemma checks that would settle it, written out with the
/// function's and the predicates' own names, ready to complete with the condition under which each holds.
[<Fact>]
let ``an unproved tree rule suggests the lemma checks to write`` () =
    let text = IO.File.ReadAllText(IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "trees", "search.elm"))
    let report = Proofs.run [ source "Recursive" text ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "insert/Tree.invariant1")
    Assert.NotEqual(Checks.Verdict.Proved, answer.Verdict)
    Assert.Contains("checks/", answer.Diagnostic.Hint)
    Assert.Contains(
        "insertKeepsAllBelow b k t = not (allBelow b t) || allBelow b (Recursive.insert k t)",
        answer.Diagnostic.Hint
    )
    Assert.Contains(
        "insertKeepsAllAbove b k t = not (allAbove b t) || allAbove b (Recursive.insert k t)",
        answer.Diagnostic.Hint
    )
