/// Defects found with rule projects the checker had not seen. The fixtures use different names so the fixes stay general.
module DotElm.Tests.ChecksUnseenTests

open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.GenerateTests
open Xunit

let private run sources =
    Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run(lower sources)

[<Fact>]
let ``a guarded value handed to a function argument still appears`` () =
    let report =
        run [
            source
                "Table"
                ("module Table exposing (Booking(..), Table, badCallback, goodCallback)\ntype Table = Table Int Int\ninvariant (Table used size) -> used <= size\ntype Booking = Reserved Table | Declined String\ngoodCallback : (Table -> b) -> Table -> b\ngoodCallback use table = use table\nbadCallback : (Table -> b) -> Int -> b\nbadCallback use n = use (Table n 1)\n")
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
                ("module Table exposing (Table, add, taken)\ntype Table = Table Int Int\ninvariant (Table used size) -> used <= size\ninvariant (Table used size) -> used >= 0 && size <= 100\ntaken : Table -> Int\ntaken (Table used _) = used\nadd : Int -> Table -> Table\nadd n ((Table used size) as t) = if n >= 0 && n <= size - used then Table (used + n) size else t\n")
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
                ("module Impossible exposing (Thing, make)\ntype Thing = Thing Int\ninvariant (Thing number) -> number > 5\ninvariant (Thing number) -> number < 5\nmake : Thing -> Thing\nmake t = t\n")
            source
                "Table"
                ("module Table exposing (Table, open)\ntype Table = Table Int\ninvariant (Table number) -> number >= 0\nopen : Table\nopen = Table 0\n")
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
let ``a warm quick tier settles the diagram answers instead of exhausting its budget`` () =
    let sources = [
        source
            "Room"
            ("module Room exposing (Booking(..), Room, add, bad, make, taken, wrap)\ntype Room = Room Int Int\ninvariant (Room used size) -> used <= size\ninvariant (Room used size) -> used >= 0 && size <= 500\ntype Booking = Reserved Room | Refused String\ntaken : Room -> Int\ntaken (Room used _) = used\nmake : Int -> Room\nmake n = Room n (n + 1)\nadd : Int -> Room -> Room\nadd n ((Room used size) as r) = if n >= 0 && n <= size - used then Room (used + n) size else r\nbad : Int -> Room\nbad n = Room n 1\nwrap : Room -> Maybe (Room, { value : Room })\nwrap r = Just (r, { value = r })\n")
        {
            source
                "Laws"
                "module Laws exposing (..)\nimport Room exposing (Room)\nneverLoses : Int -> Room -> Bool\nneverLoses n r = Room.taken (Room.add n r) >= Room.taken r\nfromRule : Room -> Bool\nfromRule r = Room.taken r <= 500\n" with
                Path = "checks/Laws.elm"
        }
    ]
    let checker =
        Checks.Checker(
            Generated.library,
            Bootstrap.contents catalog.Value,
            TestSurroundings.current (),
            clock = TestSurroundings.calm,
            patience = TestSurroundings.patience
        )
    checker.Run(lower sources) |> ignore
    let edited =
        lower (
            sources
            |> List.map (fun s ->
                if s.Path = "src/Room.elm" then
                    { s with Text = s.Text.Replace("Room n (n + 1)", "Room (n + 1) (n + 2)") }
                else
                    s)
        )
    let report = checker.Run(edited, quick = true)
    Assert.DoesNotContain(report.Answers, fun a -> a.Diagnostic.Found.Contains "budget exhausted")
    Assert.Equal(Checks.Verdict.Proved, (report.Answers |> List.find (fun a -> a.Property.Name = "neverLoses")).Verdict)
    Assert.Equal(Checks.Verdict.Proved, (report.Answers |> List.find (fun a -> a.Property.Name = "fromRule")).Verdict)

[<Fact>]
let ``string char and float literals a rule does not look at do not stop the proof`` () =
    let report =
        run [
            source
                "Room"
                ("module Room exposing (Booking(..), Room, describe, good)\ntype Room = Room Int Int\ninvariant (Room used size) -> used <= size\ntype Booking = Reserved Room | Declined String\ngood : Room -> Booking\ngood (Room used size) = if used < size then Reserved (Room (used + 1) size) else Declined \"full\"\ndescribe : Room -> { tag : Char, ratio : Float, room : Room }\ndescribe r = { tag = 'x', ratio = 0.5, room = r }\n")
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
                ("module Table exposing (Table, add)\ntype Table = Table Int Int\ninvariant (Table used size) -> used <= size\ninvariant (Table used size) -> used >= 0 && size <= 100\nadd : Int -> Table -> Table\nadd n ((Table used size) as t) = if n >= 0 && n <= size - used then Table (used + n) size else t\n")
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
                "module Card exposing (Card, good, bad)\ntype Card = Card String Int\ninvariant (Card _ number) -> number >= 0\ngood : String -> Card -> Result String Card\ngood label (Card _ n) = if n >= 0 then Ok (Card label n) else Err \"negative\"\nbad : String -> Int -> Result String Card\nbad label n = Ok (Card label n)\n"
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
    let answer =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(lower [ laws ])
            .Answers
        |> Assert.Single
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.True(answer.Samples > 0)

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``recursive inputs run compiled cases without pretending induction`` quick =
    let laws = {
        source
            "Laws"
            "module Laws exposing (.. )\ntype Tree a = Empty | Fork (Tree a) a (Tree a)\nsize t = case t of\n    Empty -> 0\n    Fork l _ r -> 1 + size l + size r\nbad : Tree Int -> Bool\nbad t = size t /= 1\ngood : Tree Int -> Bool\ngood t = size t >= 0\n" with
            Path = "checks/Laws.elm"
    }
    let report =
        Checks
            .Checker(
                Generated.library,
                Bootstrap.contents catalog.Value,
                TestSurroundings.current (),
                clock = (if quick then TestSurroundings.calm else Elapsed.live)
            )
            .Run(lower [ laws ], quick = quick)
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
    let report =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(lower [ laws ])
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "bad")
    Assert.Equal(Checks.Verdict.Refuted, bad.Verdict)

[<Fact>]
let ``a recursive type with no finite value says so without looping`` () =
    let laws = {
        source "Laws" "module Laws exposing (.. )\ntype Loop = Again Loop\np : Loop -> Bool\np x = x == x\n" with
            Path = "checks/Laws.elm"
    }
    let answer =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(lower [ laws ])
            .Answers
        |> Assert.Single
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("no finite value", answer.Diagnostic.Found)
    Assert.Equal(0, answer.Samples)
    Assert.Contains("0 generated cases ran", answer.Diagnostic.Found)
    Assert.Contains("size reached 0", answer.Diagnostic.Found)

[<Fact>]
let ``recursive inputs rejected by quick compilation limits still report zero coverage`` () =
    let bindings = [ for n in 0..40 -> $"        a{n} = tree == tree" ] |> String.concat "\n"
    let result = [ for n in 0..40 -> $"a{n}" ] |> String.concat " && "
    let laws = {
        source
            "Laws"
            ($"module Laws exposing (.. )\ntype Tree = E | N Int Tree\ngood : Tree -> Bool\ngood tree =\n    let\n{bindings}\n    in\n    {result}\n") with
            Path = "checks/Laws.elm"
    }
    let answer =
        Checks
            .Checker(
                Generated.library,
                Bootstrap.contents catalog.Value,
                TestSurroundings.current (),
                clock = TestSurroundings.calm,
                patience = TestSurroundings.patience
            )
            .Run(lower [ laws ], quick = true)
            .Answers
        |> Assert.Single
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("compilation-work budget", answer.Diagnostic.Found)
    Assert.Contains("0 generated cases ran", answer.Diagnostic.Found)
    Assert.Contains("size reached 0", answer.Diagnostic.Found)

[<Fact>]
let ``full recursive sampling has an aggregate per property deadline`` () =
    let laws = {
        // A sum of any length can grow too large, so no proof is found: only sampling can answer.
        source
            "Laws"
            ("module Laws exposing (.. )\ntype Nest = Z | S Int Nest\ngood : Nest -> Bool\n"
             + "good x = total x == total x\n"
             + "total : Nest -> Int\ntotal x = case x of\n    S n rest -> n + total rest\n    Z -> 0\n") with
            Path = "checks/Laws.elm"
    }
    let mutable ticks = 0L
    let clock () =
        ticks <- ticks + 6001L
        ticks
    let answer =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current (), clock = clock)
            .Run(lower [ laws ])
            .Answers
        |> Assert.Single
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Equal(1, answer.Samples)
    Assert.Contains("sampling time budget", answer.Diagnostic.Found)
    Assert.Contains("size reached 0", answer.Diagnostic.Found)

[<Fact>]
let ``shrinking retries smaller structures after payloads change and replays the minimum`` () =
    let laws = {
        source
            "Laws"
            "module Laws exposing (.. )\ntype Nest = Z | S Bool Int Nest\nbad : Nest -> Bool\nbad tree = case tree of\n    S flag n (S _ _ Z) -> not (flag && n == 0)\n    S flag _ (S _ _ (S _ _ Z)) -> not flag\n    _ -> True\n" with
            Path = "checks/Laws.elm"
    }
    let report =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(lower [ laws ])
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Equal(2, answer.Counterexample.Value.Split("S ").Length - 1)
    Assert.Contains("True 0", answer.Counterexample.Value)
    Assert.Equal(1, report.Replayed)

[<Fact>]
let ``recursive scalar samples mix equal keys with different neighbouring payloads`` () =
    let laws = {
        source
            "Laws"
            "module Laws exposing (.. )\ntype Tree = Empty | Node Int Int Tree\nbad : Int -> Int -> Tree -> Bool\nbad key value tree = case tree of\n    Empty -> True\n    Node stored old _ -> key /= stored || value == old\n" with
            Path = "checks/Laws.elm"
    }
    let answer =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(lower [ laws ])
            .Answers
        |> Assert.Single
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)

[<Fact>]
let ``guarded recursive inputs also use public construction chains`` () =
    let report =
        run [
            source
                "Chain"
                "module Chain exposing (Chain, seed, grow, length)\ntype Chain = End | Link Int Chain\ninvariant value -> case value of\n    End -> False\n    Link number _ -> number == 77\nseed : Chain\nseed = Link 77 End\ngrow : Chain -> Chain\ngrow value = Link 77 value\nlength : Chain -> Int\nlength value = case value of\n    End -> 0\n    Link _ rest -> 1 + length rest\n"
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
                "module Chain exposing (Chain, length)\ntype Chain = End | Link Int Chain\ninvariant value -> case value of\n    End -> False\n    Link number _ -> number == 456\nlength : Chain -> Int\nlength value = case value of\n    End -> 0\n    Link _ rest -> 1 + length rest\n"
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

let private contractChain implementation relay = [
    source
        "Cell"
        ("module Cell exposing (Cell, make, zero)\ntype Cell = Cell Int\ninvariant (Cell number) -> number >= 0\nzero : Cell\nzero = Cell 0\nmake : Int -> Cell\nmake n = "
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
let ``quick forwarding proofs compose current proved contracts without expanding implementations`` () =
    let body = List.foldBack (fun n rest -> $"if n == {n} then cell else {rest}") [ 1..12 ] "cell"
    let sources = [
        source
            "Cell"
            ($"module Cell exposing (Cell, step)\ntype Cell = Cell Int\ninvariant (Cell number) -> number >= 0\nstep : Int -> Cell -> Cell\nstep n cell = {body}\n")
        source
            "Relay"
            "module Relay exposing (forward)\nimport Cell exposing (Cell)\nforward : Int -> Cell -> Cell\nforward n cell = Cell.step n (Cell.step n (Cell.step n (Cell.step n cell)))\n"
        source
            "Client"
            "module Client exposing (forward)\nimport Cell exposing (Cell)\nimport Relay\nforward : Int -> Cell -> Cell\nforward n cell = Relay.forward n (Relay.forward n cell)\n"
    ]
    let report =
        Checks
            .Checker(
                Generated.library,
                Bootstrap.contents catalog.Value,
                TestSurroundings.current (),
                clock = TestSurroundings.calm,
                patience = TestSurroundings.patience
            )
            .Run(lower sources, quick = true)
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
    let checker = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
    let check implementation expected =
        let report = checker.Run(lower (contractChain implementation "Cell.make n"))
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
    let checker = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
    for sources, expected in
        [
            sources, Checks.Verdict.Unknown
            contractChain "Cell 0" "Cell.make 0", Checks.Verdict.Proved
            sources, Checks.Verdict.Unknown
        ] do
        let report = checker.Run(lower sources)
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
                ("module Room exposing (Room, bad)\ntype Room = Room Int Int\ninvariant (Room used size) -> used <= size\nbad : Room\nbad = Room 11 10\n")
        ]
    let answer = report.Answers |> List.find (fun a -> a.Property.Name = "bad/Room.invariant1")
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.DoesNotContain("arguments", answer.Diagnostic.Found)
    Assert.True(answer.Counterexample.IsNone)

[<Fact>]
let ``cheap properties placed after an expensive one are still answered in the quick tier`` () =
    let laws = {
        source
            "Laws"
            "module Laws exposing (..)\nexpensive : Int -> Int -> Bool\nexpensive a b = not (a > 0 && b > 0 && a < 1000 && b < 1000) || a * b == b * a\ncheapProved : Int -> Bool\ncheapProved n = n == n\ncheapRefuted : Int -> Bool\ncheapRefuted n = n /= 1\ncheapAlsoProved : Int -> Bool\ncheapAlsoProved n = not (n > 100) || n > 0\n" with
            Path = "checks/Laws.elm"
    }
    let checker =
        Checks.Checker(
            Generated.library,
            Bootstrap.contents catalog.Value,
            TestSurroundings.current (),
            clock = TestSurroundings.calm,
            patience = TestSurroundings.patience
        )
    let report = checker.Run(lower [ laws ], quick = true)
    let verdict name = (report.Answers |> List.find (fun a -> a.Property.Name = name)).Verdict
    Assert.Equal(Checks.Verdict.Proved, verdict "cheapProved")
    Assert.Equal(Checks.Verdict.Refuted, verdict "cheapRefuted")
    Assert.Equal(Checks.Verdict.Proved, verdict "cheapAlsoProved")
    Assert.DoesNotContain(
        report.Answers,
        fun a -> a.Property.Name.StartsWith "cheap" && a.Diagnostic.Found.Contains "budget exhausted"
    )

/// Where the time of a thread cannot be asked, that of the whole process counts, so nothing may work beside this.
[<Xunit.Collection("serial")>]
module Alone =
    let private verdict clock =
        let laws = {
            source
                "Laws"
                ("module Laws exposing (.. )\ntype Colour = Red | Green\nsame : (Colour -> Int) -> Colour -> Bool\n"
                 + "same f c =\n    c /= Red || f c == f Red\n") with
                Path = "checks/Laws.elm"
        }
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current (), clock = clock)
            .Run(lower [ laws ])
            .Answers
        |> Assert.Single
        |> fun answer -> answer.Verdict, answer.Diagnostic.Found

    /// Every look at the clock costs 100 ms here, as on a busy computer, and hardly any work is done in that time.
    [<Fact>]
    let ``time spent waiting for a busy computer does not turn a proof into a doubt`` () =
        let mutable ticks = 0L
        let calm = verdict (fun () -> 0L)
        let busy =
            verdict (fun () ->
                ticks <- ticks + 100L
                ticks)
        Assert.Equal(Checks.Verdict.Proved, fst calm)
        Assert.Equal(calm, busy)

    /// The same, while other threads of this process work much harder than the check does.
    [<Fact>]
    let ``work that other threads do meanwhile does not turn a proof into a doubt`` () =
        use stop = new System.Threading.CancellationTokenSource()
        let work () =
            while not stop.IsCancellationRequested do
                System.Threading.Thread.SpinWait 1000
        let threads = [ for _ in 1..4 -> System.Threading.Thread(work, IsBackground = true) ]
        for thread in threads do
            thread.Start()
        let mutable ticks = 0L
        let busy =
            verdict (fun () ->
                System.Threading.Thread.Sleep 40
                ticks <- ticks + 100L
                ticks)
        stop.Cancel()
        for thread in threads do
            thread.Join()
        Assert.Equal(verdict (fun () -> 0L), busy)
