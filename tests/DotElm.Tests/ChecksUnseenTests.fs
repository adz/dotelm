/// Defects found with rule projects the checker had not seen. The fixtures use different names so the fixes stay general.
module DotElm.Tests.ChecksUnseenTests

open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit

let private run sources = Proofs.run sources

[<Fact>]
let ``a guarded value handed to a function argument still appears`` () =
    let report =
        run [
            source
                "Table"
                ("module Table exposing (Booking(..), Table, badCallback, goodCallback)\ntype Table =\n    \
                 invariant (Table used size) -> used <= size\n    | Table Int Int\n\
                 type Booking = Reserved Table | Declined String\ngoodCallback : (Table -> b) -> Table -> b\n\
                 goodCallback use table = use table\nbadCallback : (Table -> b) -> Int -> b\n\
                 badCallback use n = use (Table n 1)\n")
        ]
    let names = report.Answers |> List.map (fun a -> a.Property.Name)
    Assert.Contains("badCallback/Table.invariant1", names)
    Assert.Contains("goodCallback/Table.invariant1", names)
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "badCallback/Table.invariant1")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "goodCallback/Table.invariant1")
    Assert.Equal(Checks.Verdict.Proved, good.Verdict)

[<Fact>]
let ``laws assume the rules of their guarded arguments`` () =
    let report =
        run [
            source
                "Table"
                ("module Table exposing (Table, add, taken)\ntype Table =\n    \
                 invariant (Table used size) -> used <= size\n    \
                 invariant (Table used size) -> used >= 0 && size <= 100\n    | Table Int Int\n\
                 taken : Table -> Int\ntaken (Table used _) = used\nadd : Int -> Table -> Table\n\
                 add n ((Table used size) as t) = if n >= 0 && n <= size - used then Table (used + n) size else t\n\
                 ")
            {
                source
                    "Laws"
                    "module Laws exposing (..)\nimport Table exposing (Table)\ntrueFromRule : Table -> Bool\ntrueFromRule t = Table.taken t <= 100\ntrueNeverLoses : Int -> Table -> Bool\ntrueNeverLoses n t = Table.taken (Table.add n t) >= Table.taken t\nfalseAlwaysAdds : Int -> Table -> Bool\nfalseAlwaysAdds n t = Table.taken (Table.add n t) == Table.taken t + n\n" with
                    Path = "checks/Laws.elm"
            }
        ]
    let answer name = report.Answers |> List.find (fun a -> a.Property.Name = name)
    Assert.Equal(Checks.Verdict.Proved, (answer "trueFromRule").Verdict)
    Assert.Equal(Checks.Verdict.Proved, (answer "trueNeverLoses").Verdict)
    Assert.Equal(Checks.Verdict.Refuted, (answer "falseAlwaysAdds").Verdict)

[<Fact>]
let ``one contradictory type leaves other types alone`` () =
    let report =
        run [
            source
                "Impossible"
                ("module Impossible exposing (Thing, make)\ntype Thing =\n    \
                 invariant (Thing number) -> number > 5\n    invariant (Thing number) -> number < 5\n    \
                 | Thing Int\nmake : Thing -> Thing\nmake t = t\n")
            source
                "Table"
                ("module Table exposing (Table, open)\ntype Table =\n    \
                 invariant (Table number) -> number >= 0\n    | Table Int\nopen : Table\nopen = Table 0\n")
        ]
    let openAnswer = report.Answers |> List.find (fun a -> a.Property.Name = "open/Table.invariant1")
    Assert.Equal(Checks.Verdict.Proved, openAnswer.Verdict)
    Assert.DoesNotContain(
        report.Answers,
        fun a -> a.Property.Name.StartsWith "open/" && a.Diagnostic.Found.Contains "contradict"
    )
    let makeAnswers = report.Answers |> List.filter (fun a -> a.Property.Name.StartsWith "make/")
    Assert.NotEmpty makeAnswers
    for a in makeAnswers do
        Assert.Equal(Checks.Verdict.Unknown, a.Verdict)
    let named =
        report.Answers
        |> List.filter (fun a ->
            a.Diagnostic.Found.Contains "Thing.invariant1" && a.Diagnostic.Found.Contains "Thing.invariant2")
    Assert.Single named

[<Fact>]
let ``string char and float literals a rule does not look at do not stop the proof`` () =
    let report =
        run [
            source
                "Room"
                ("module Room exposing (Booking(..), Room, describe, good)\ntype Room =\n    \
                 invariant (Room used size) -> used <= size\n    | Room Int Int\n\
                 type Booking = Reserved Room | Declined String\ngood : Room -> Booking\n\
                 good (Room used size) = if used < size then Reserved (Room (used + 1) size) else Declined \"full\"\n\
                 describe : Room -> { tag : Char, ratio : Float, room : Room }\n\
                 describe r = { tag = 'x', ratio = 0.5, room = r }\n")
        ]
    let answer name = report.Answers |> List.find (fun a -> a.Property.Name = name)
    Assert.Equal(Checks.Verdict.Proved, (answer "good/Room.invariant1").Verdict)
    Assert.Equal(Checks.Verdict.Proved, (answer "describe/Room.invariant1").Verdict)

[<Fact>]
let ``a caller preserving another module's proved rules is proved`` () =
    let report =
        run [
            source
                "Table"
                ("module Table exposing (Table, add)\ntype Table =\n    \
                 invariant (Table used size) -> used <= size\n    \
                 invariant (Table used size) -> used >= 0 && size <= 100\n    | Table Int Int\n\
                 add : Int -> Table -> Table\n\
                 add n ((Table used size) as t) = if n >= 0 && n <= size - used then Table (used + n) size else t\n\
                 ")
            source
                "Desk"
                ("module Desk exposing (twice)\nimport Table exposing (Table)\ntwice : Int -> Table -> Table\ntwice n t = Table.add n (Table.add n t)\n")
        ]
    let answer = report.Answers |> List.find (fun a -> a.Property.Name = "twice/Table.invariant1")
    Assert.Equal(Checks.Verdict.Proved, answer.Verdict)

[<Fact>]
let ``uninspected text inputs do not block result rules or their premises`` () =
    let report =
        run [
            source
                "Card"
                "module Card exposing (Card, good, bad)\ntype Card =\n    \
                 invariant (Card _ number) -> number >= 0\n    | Card String Int\n\
                 good : String -> Card -> Result String Card\n\
                 good label (Card _ n) = if n >= 0 then Ok (Card label n) else Err \"negative\"\n\
                 bad : String -> Int -> Result String Card\nbad label n = Ok (Card label n)\n"
        ]
    let find name = report.Answers |> List.find (fun a -> a.Property.Name = name)
    Assert.Equal(Checks.Verdict.Proved, (find "good/Card.invariant1").Verdict)
    Assert.Equal(Checks.Verdict.Refuted, (find "bad/Card.invariant1").Verdict)
    Assert.Contains("\"", (find "bad/Card.invariant1").Counterexample.Value)

[<Fact>]
let ``sampling text cannot prove that its finite vocabulary covers every string`` () =
    let laws = {
        source "Laws" "module Laws exposing (.. )\np : String -> Bool\np s = s /= \"not-in-the-samples\"\n" with
            Path = "checks/Laws.elm"
    }
    let answer = Proofs.run [ laws ] |> fun report -> Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.True(answer.Samples > 0)

[<Fact>]
let ``recursive inputs run compiled cases without pretending induction`` () =
    let laws = {
        source
            "Laws"
            "module Laws exposing (.. )\ntype Tree a = Empty | Fork (Tree a) a (Tree a)\nsize t = case t of\n    Empty -> 0\n    Fork l _ r -> 1 + size l + size r\nbad : Tree Int -> Bool\nbad t = size t /= 1\ngood : Tree Int -> Bool\ngood t = size t >= 0\n" with
            Path = "checks/Laws.elm"
    }
    let report = Proofs.run [ laws ]
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "bad")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)
    Assert.Contains("Fork", bad.Counterexample.Value)
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "good")
    Assert.Equal(Checks.Verdict.Unknown, good.Verdict)
    Assert.True(good.Samples > 0, good.Diagnostic.Found)
    Assert.Contains("size", good.Diagnostic.Found)

[<Theory>]
[<InlineData("type Nest = Stop | More (List Nest)", "More [Stop]")>]
[<InlineData("type Nest = Stop | More (Maybe Nest)", "More (Just Stop)")>]
[<InlineData("type Nest = Stop | More { child : Nest }", "More { child = Stop }")>]
[<InlineData("type Nest = Stop | More (Int, Nest)", "More (0, Stop)")>]
[<InlineData("type Nest = Stop | More Other\\ntype Other = Next Nest", "More (Next Stop)")>]
let ``small recursive shapes include recursion through data wrappers`` (declaration: string) example =
    let declaration = declaration.Replace("\\n", "\n")
    let laws = {
        source
            "Laws"
            ($"module Laws exposing (.. )\n{declaration}\nbad : Nest -> Bool\nbad value = value /= ({example})\n") with
            Path = "checks/Laws.elm"
    }
    let report = Proofs.run [ laws ]
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "bad")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)

[<Fact>]
let ``a recursive type with no finite value says so without looping`` () =
    let laws = {
        source "Laws" "module Laws exposing (.. )\ntype Loop = Again Loop\np : Loop -> Bool\np x = x == x\n" with
            Path = "checks/Laws.elm"
    }
    let answer = Proofs.run [ laws ] |> fun report -> Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("no finite value", answer.Diagnostic.Found)
    Assert.Equal(0, answer.Samples)

[<Fact>]
let ``shrinking retries smaller structures after payloads change and replays the minimum`` () =
    let laws = {
        source
            "Laws"
            "module Laws exposing (.. )\ntype Nest = Z | S Bool Int Nest\nbad : Nest -> Bool\nbad tree = case tree of\n    S flag n (S _ _ Z) -> not (flag && n == 0)\n    S flag _ (S _ _ (S _ _ Z)) -> not flag\n    _ -> True\n" with
            Path = "checks/Laws.elm"
    }
    let report = Proofs.run [ laws ]
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Equal(2, answer.Counterexample.Value.Split("S ").Length - 1)
    Assert.Contains("True 0", answer.Counterexample.Value)

[<Fact>]
let ``recursive scalar samples mix equal keys with different neighbouring payloads`` () =
    let laws = {
        source
            "Laws"
            "module Laws exposing (.. )\ntype Tree = Empty | Node Int Int Tree\nbad : Int -> Int -> Tree -> Bool\nbad key value tree = case tree of\n    Empty -> True\n    Node stored old _ -> key /= stored || value == old\n" with
            Path = "checks/Laws.elm"
    }
    let answer = Proofs.run [ laws ] |> fun report -> Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)

[<Fact>]
let ``guarded recursive inputs also use public construction chains`` () =
    let report =
        run [
            source
                "Chain"
                "module Chain exposing (Chain, seed, grow, length)\ntype Chain =\n    \
                 invariant value -> case value of\n        End -> False\n        \
                 Link number _ -> number == 77\n    | End | Link Int Chain\nseed : Chain\nseed = Link 77 End\n\
                 grow : Chain -> Chain\ngrow value = Link 77 value\nlength : Chain -> Int\n\
                 length value = case value of\n    End -> 0\n    Link _ rest -> 1 + length rest\n"
            {
                source
                    "Laws"
                    "module Laws exposing (.. )\nimport Chain exposing (Chain)\nbad : Chain -> Bool\nbad value = Chain.length value /= 2\ngood : Chain -> Bool\ngood value = Chain.length value >= 1\n" with
                    Path = "checks/Laws.elm"
            }
        ]
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "bad")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)
    Assert.Contains("Chain.grow", bad.Counterexample.Value)
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "good")
    Assert.Equal(Checks.Verdict.Unknown, good.Verdict)
    Assert.Contains("met assumptions", good.Diagnostic.Found)
    Assert.DoesNotContain("none met", good.Diagnostic.Found)

[<Fact>]
let ``zero admissible recursive cases is stated plainly rather than counted as passing`` () =
    let report =
        run [
            source
                "Chain"
                "module Chain exposing (Chain, length)\ntype Chain =\n    invariant value -> case value of\n        \
                 End -> False\n        Link number _ -> number == 456\n    | End | Link Int Chain\n\
                 length : Chain -> Int\nlength value = case value of\n    End -> 0\n    \
                 Link _ rest -> 1 + length rest\n"
            {
                source
                    "Laws"
                    "module Laws exposing (.. )\nimport Chain exposing (Chain)\ngood : Chain -> Bool\ngood value = Chain.length value >= 1\n" with
                    Path = "checks/Laws.elm"
            }
        ]
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "good")
    Assert.Equal(Checks.Verdict.Unknown, good.Verdict)
    Assert.Contains("none met the assumptions", good.Diagnostic.Found)

let private marks requires ensures rest =
    source
        "Marks"
        ("module Marks exposing (Marks, first, none, over)\ntype Marks = None | Mark Int Marks\n\
          none : Marks\nnone = None\nover : Int -> Marks -> Marks\nover number marks =\n"
         + requires
         + "    Mark (number + 1) marks\nfirst : Marks -> Int\nfirst marks =\n"
         + ensures
         + "    case marks of\n        None -> 0\n        Mark number _ -> number\n"
         + rest)

let private aboutFirst sources =
    let report = Proofs.run sources
    report.Answers |> List.find (fun answer -> answer.Property.Name.StartsWith "first/")

/// Nothing but `over` adds a mark, and it can't be called with the largest number. So no program has the smallest one.
[<Fact>]
let ``a value that no program can make breaks no promise`` () =
    let requires = "    requires number < 9223372036854775807\n"
    let answer = aboutFirst [ marks requires "    ensures result > -9223372036854775808\n" "" ]
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("met assumptions", answer.Diagnostic.Found)
    let wrong = aboutFirst [ marks requires "    ensures result < 2\n" "" ]
    Assert.Equal(Checks.Verdict.Refuted, wrong.Verdict)
    Assert.Equal(Some "(Marks.over 1 Marks.none)", wrong.Counterexample)

[<Fact>]
let ``what a value asks of the numbers in it is told when no sample keeps it`` () =
    let answer = aboutFirst [ marks "    requires number == 77\n" "    ensures result /= 78\n" "" ]
    // Only the value without a mark is left, which says nothing about the others.
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Matches(@"\d+ generated cases ran; \d+ met assumptions", answer.Diagnostic.Found)
    Assert.True((answer.Met < answer.Samples), $"{answer.Met} of {answer.Samples}")

/// A call inside the value breaks the promise, and so does one of an argument in a list.
[<Fact>]
let ``no example holds a call that breaks a requires, however deep it is`` () =
    let counted =
        "total : List Marks -> Int\ntotal all =\n    ensures result < 3\n    case all of\n        [] -> 0\n        \
         one :: others -> depth one + total others\ndepth : Marks -> Int\ndepth marks =\n    case marks of\n        \
         None -> 0\n        Mark _ rest -> 1 + depth rest\n"
    let sources = [
        let text = marks "    requires number < 0\n" "" counted
        { text with Text = text.Text.Replace("exposing (Marks, ", "exposing (Marks, total, ") }
    ]
    let answer = (Proofs.run sources).Answers |> List.find (fun answer -> answer.Property.Name.StartsWith "total/")
    // Each list item and each mark counts, so what is small enough to be tried has at most two marks.
    Assert.NotEqual(Checks.Verdict.Proved, answer.Verdict)
    for number in System.Text.RegularExpressions.Regex.Matches(defaultArg answer.Counterexample "", @"over (\d+)") do
        Assert.Fail $"over {number.Groups[1].Value} can't be called"

/// A check can promise something too, and asks nothing of its argument.
[<Fact>]
let ``a check with a promise of its own runs with values that functions make`` () =
    let law claim =
        let text =
            $"module Laws exposing (.. )\nimport Marks exposing (Marks)\nsteady : Marks -> Bool\nsteady marks =\n    \
              ensures result\n    Marks.first marks {claim}\n"
        { source "Laws" text with Path = "checks/Laws.elm" }
    let verdicts claim =
        (Proofs.run [ marks "    requires number < 0\n" "" ""; law claim ]).Answers
        |> List.filter (fun answer -> answer.Property.Name.StartsWith "steady")
        |> List.map _.Verdict
        |> List.distinct
    Assert.Equal<Checks.Verdict list>([ Checks.Verdict.Unknown ], verdicts "<= 0")
    Assert.Equal<Checks.Verdict list>([ Checks.Verdict.Refuted ], verdicts "== 0")

/// Inside its module a function can be given a value that the others never give away.
[<Fact>]
let ``a function that a module keeps to itself is tried with any value of its types`` () =
    let inner = "second : Marks -> Int\nsecond marks =\n    ensures result < 5\n    first marks\n"
    let used = "both : Int\nboth = second (Mark 7 None)\n"
    let text = marks "    requires number < 0\n" "" (inner + used)
    let sources = [ { text with Text = text.Text.Replace("exposing (Marks, ", "exposing (Marks, both, ") } ]
    let answer = (Proofs.run sources).Answers |> List.find (fun answer -> answer.Property.Name = "second/ensures1")
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)

/// The functions of the module take data of any size too.
[<Fact>]
let ``a hidden value made of a list still shows what is wrong`` () =
    let report =
        Proofs.run [
            source
                "Pile"
                "module Pile exposing (Pile, fromList, height)\ntype Pile = Bottom | On Int Pile\n\
                 fromList : List Int -> Pile\nfromList items =\n    case items of\n        [] -> Bottom\n        \
                 first :: rest -> On first (fromList rest)\nheight : Pile -> Int\nheight pile =\n    \
                 ensures result < 2\n    case pile of\n        Bottom -> 0\n        On _ rest -> 1 + height rest\n"
        ]
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "height/ensures1")
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Equal(Some "(Pile.fromList [0, 0])", answer.Counterexample)

let private contractChain implementation relay = [
    source
        "Cell"
        ("module Cell exposing (Cell, make, zero)\ntype Cell =\n    invariant (Cell number) -> number >= 0\n    \
         | Cell Int\nzero : Cell\nzero = Cell 0\nmake : Int -> Cell\nmake n = "
         + implementation
         + "\n")
    source
        "Relay"
        ("module Relay exposing (forward)\nimport Cell exposing (Cell)\nforward : Int -> Cell\nforward n = "
         + relay
         + "\n")
    source
        "Client"
        "module Client exposing (forward)\nimport Cell exposing (Cell)\nimport Relay\nforward : Int -> Cell\nforward n = Relay.forward n\n"
]

[<Fact>]
let ``forwarding proofs compose current proved contracts without expanding implementations`` () =
    let body = List.foldBack (fun n rest -> $"if n == {n} then cell else {rest}") [ 1..12 ] "cell"
    let sources = [
        source
            "Cell"
            ($"module Cell exposing (Cell, step)\ntype Cell =\n    invariant (Cell number) -> number >= 0\n    \
             | Cell Int\nstep : Int -> Cell -> Cell\nstep n cell = {body}\n")
        source
            "Relay"
            "module Relay exposing (forward)\nimport Cell exposing (Cell)\nforward : Int -> Cell -> Cell\nforward n cell = Cell.step n (Cell.step n (Cell.step n (Cell.step n cell)))\n"
        source
            "Client"
            "module Client exposing (forward)\nimport Cell exposing (Cell)\nimport Relay\nforward : Int -> Cell -> Cell\nforward n cell = Relay.forward n (Relay.forward n cell)\n"
    ]
    let report = Proofs.run sources
    Assert.DoesNotContain(report.Answers, fun a -> a.Verdict <> Checks.Verdict.Proved)

[<Fact>]
/// The argument work (`^`) is not modelled, but every Cell that forward returns comes from Cell.make, which is
/// proved to keep the rule for any input: the proof says so instead of claiming to have modelled the argument.
let ``forwarding contracts prove unmodelled argument work only through the provider's own proof`` () =
    let report = run (contractChain "Cell (if n >= 0 then n else 0)" "Cell.make (n ^ 1)")
    let relay =
        report.Answers
        |> List.find (fun a -> a.Property.Module.Name = [ "Relay" ] && a.Property.Name = "forward/Cell.invariant1")
    Assert.Equal(Checks.Verdict.Proved, relay.Verdict)
    Assert.Contains("comes from its inputs and Cell.make", relay.Diagnostic.Found)
    let broken = run (contractChain "Cell n" "Cell.make (n ^ 1)")
    let relay =
        broken.Answers
        |> List.find (fun a -> a.Property.Module.Name = [ "Relay" ] && a.Property.Name = "forward/Cell.invariant1")
    Assert.NotEqual(Checks.Verdict.Proved, relay.Verdict)

[<Fact>]
let ``a three module caller replays failing providers and follows resident changes both ways`` () =
    let known = Proofs.known ()
    let check implementation expected =
        let report = Proofs.runWith known own (contractChain implementation "Cell.make n")
        for home in [ "Cell"; "Relay"; "Client" ] do
            let name = if home = "Cell" then "make/Cell.invariant1" else "forward/Cell.invariant1"
            let result =
                report.Answers |> List.find (fun a -> a.Property.Module.Name = [ home ] && a.Property.Name = name)
            Assert.Equal(expected, result.Verdict)
            if expected = Checks.Verdict.Refuted then
                Assert.Contains("compiled code", result.Diagnostic.Found)
                Assert.True(result.Counterexample.IsSome)
    check "Cell (if n >= 0 then n else 0)" Checks.Verdict.Proved
    check "Cell n" Checks.Verdict.Refuted
    check "Cell (if n >= 0 then n else 0)" Checks.Verdict.Proved
    check "Cell n" Checks.Verdict.Refuted

[<Fact>]
let ``unrefuted callers lead with the failing provider through every contract step`` () =
    let report = run (contractChain "Cell n" "if n >= 0 then Cell.make n else Cell.zero")
    for home in [ "Relay"; "Client" ] do
        let result =
            report.Answers
            |> List.find (fun a -> a.Property.Module.Name = [ home ] && a.Property.Name = "forward/Cell.invariant1")
        Assert.Equal(Checks.Verdict.Unknown, result.Verdict)
        Assert.StartsWith(
            "tested, not proved: relies on Cell.make, which fails rule Cell.invariant1: fix that first",
            result.Diagnostic.Found
        )

[<Fact>]
let ``unknown providers stay conditional through a three module chain`` () =
    let sources = contractChain "if n == 0 then Cell 0 else make (n - 1)" "Cell.make 0"
    let known = Proofs.known ()
    for sources, expected in
        [
            sources, Checks.Verdict.Unknown
            contractChain "Cell 0" "Cell.make 0", Checks.Verdict.Proved
            sources, Checks.Verdict.Unknown
        ] do
        let report = Proofs.runWith known own sources
        for home in [ "Relay"; "Client" ] do
            let result =
                report.Answers
                |> List.find (fun a -> a.Property.Module.Name = [ home ] && a.Property.Name = "forward/Cell.invariant1")
            Assert.Equal(expected, result.Verdict)
            if expected = Checks.Verdict.Unknown then
                Assert.Contains(
                    "holds if Cell.make keeps rule Cell.invariant1, which is unknown",
                    result.Diagnostic.Found
                )

[<Fact>]
let ``a refuted value without arguments omits the arguments part`` () =
    let report =
        run [
            source
                "Room"
                ("module Room exposing (Room, bad)\ntype Room =\n    \
                 invariant (Room used size) -> used <= size\n    | Room Int Int\nbad : Room\nbad = Room 11 10\n\
                 ")
        ]
    let answer = report.Answers |> List.find (fun a -> a.Property.Name = "bad/Room.invariant1")
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.DoesNotContain("arguments", answer.Diagnostic.Found)
    Assert.True(answer.Counterexample.IsNone)
