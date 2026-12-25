module DotElm.Tests.ChecksTests

open System
open DotElm.Compiler
open DotElm.Compiler.Core
open DotElm.Compiler.Checking
open DotElm.Tests.GenerateTests
open Xunit

let private property text = {
    source "Properties" ("module Properties exposing (..)\n" + text) with
        Path = "checks/Properties.elm"
}
let private checker () =
    Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())

let private quickChecker () =
    Checks.Checker(
        Generated.library,
        Bootstrap.contents catalog.Value,
        TestSurroundings.current (),
        clock = TestSurroundings.calm
    )

[<Fact>]
let ``commented conditions give one notice per file and are never checked`` () =
    let modules =
        lower [
            source
                "Ordinary"
                "module Ordinary exposing (identity)\nidentity : Int -> Int\nidentity number =\n--@     requires False\n--@     ensures False\n    number\n"
        ]
    let report = (checker ()).Run modules
    Assert.Empty report.Answers
    Assert.Contains("not being checked", report.Notice.Value)
    Assert.Contains("convert --from-comments", report.Notice.Value)
    Assert.Equal(1, Conditions.notices [ "Ordinary.elm", modules[appModule "Ordinary"].SourceText ] |> List.length)
    Assert.Empty(Conditions.notices [ "String.elm", "value = \"--@ requires False\"" ])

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
    let report = (checker ()).Run(lower [ property text ])
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "same")
    Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

[<Fact>]
let ``samples of a type that contains itself hold numbers that are large enough for a sum to go wrong`` () =
    let modules = lower [ property "type Chain = End | Link Int Chain\n" ]
    let chain = modules.Values |> Seq.collect _.Types |> Seq.find (fun item -> item.Name.Name = "Chain")
    let plan =
        ChecksInput.makeSampled (Map.ofList [ chain.Name, chain ]) [ Type.Named(chain.Name, []) ] 5
        |> Result.defaultWith failwith
    Assert.NotEmpty plan.Sizes
    let sums = [
        for round in 0 .. 9 * plan.Sizes.Length - 1 ->
            ChecksInput.sample plan round (Axial.Random.seeded 0) |> Seq.sumBy bigint
    ]
    Assert.True(List.max sums > 2I * bigint Int64.MaxValue - 9I, string (List.max sums))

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
    let report = (checker ()).Run(lower [ property text ])
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "claim")
    Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

/// Each step gives a list of actions with a length of its own, which the rule walks over.
[<Theory>]
[<InlineData("", "", "Proved")>]
[<InlineData("( state, [ Answer question (Refused DeviceBusy) ] )", "( state, [] )", "Refuted")>]
[<InlineData("( Idle, [ LetGo question \"the sensor was too slow\" ] )", "( Idle, [] )", "Refuted")>]
[<InlineData("( state, [] )\n\n\nhungUp", "( Idle, [] )\n\n\nhungUp", "Refuted")>]
let ``a state machine that forgets nobody is proved, and one that does is refuted`` (part: string) instead expected =
    let folder = System.IO.Path.Combine(__SOURCE_DIRECTORY__, "../../examples/protocol")
    let read (path: string) = System.IO.File.ReadAllText(System.IO.Path.Combine(folder, path))
    let gateway = read "src/Gateway.elm"
    Assert.Contains(part, gateway)
    let modules =
        lower [
            Libraries.moduleOf (read "src/Wire.elm")
            Libraries.moduleOf (read "src/Modbus/Reply.elm")
            Libraries.moduleOf (read "src/Modbus/ReadHoldingRegisters.elm")
            Libraries.moduleOf (if part = "" then gateway else gateway.Replace(part, instead))
            { Libraries.moduleOf (read "checks/GatewayChecks.elm") with Path = "checks/GatewayChecks.elm" }
        ]
    let report = (checker ()).Run(modules, quick = false)
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "everyQuestionEndsOnce")
    Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

[<Fact>]
let ``source conditions supply proof obligations with condition names and text`` () =
    let report =
        (checker ())
            .Run(
                lower [
                    source
                        "Account"
                        "module Account exposing (Account, make)\ntype Account = Account Int\ninvariant (Account amount) -> amount >= 0\nmake : Int -> Account\nmake amount =\n    requires amount >= 0\n    ensures result == Account amount\n    Account amount\n"
                ]
            )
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
    let report = (checker ()).Run(lower [ property "safe : Int -> Bool\nsafe n = n + 1 > n" ])
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Contains("9223372036854775807", answer.Counterexample.Value)
    Assert.Contains("F001", answer.Diagnostic.Found)
    Assert.Equal(1, report.Replayed)

[<Fact>]
let ``a guarded increment is proved over all signed 64 bit inputs`` () =
    let report =
        (checker ())
            .Run(lower [ property "safe : Int -> Bool\nsafe n = if n < 9223372036854775807 then n + 1 > n else True" ])
    let answer = Assert.Single report.Answers
    Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)
    Assert.Contains("64-bit", answer.Diagnostic.Found)

[<Fact>]
let ``records and custom types express a one step invariant`` () =
    let report =
        (checker ())
            .Run(
                lower [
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
            )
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
    let report = (checker ()).Run(lower [ src; checks ])
    Assert.Equal(2, report.Answers.Length)
    for name in [ "step"; "commandSelf" ] do
        let answer = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

[<Fact>]
let ``opaque effects equal themselves and only themselves`` () =
    let report =
        (checker ())
            .Run(
                lower [
                    property
                        """import Platform.Cmd exposing (Cmd)
same = Cmd.none == Cmd.none
distinct = Cmd.none /= Cmd.none
"""
                ]
            )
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
    let report = (checker ()).Run(lower [ property text ])
    let answer = Assert.Single report.Answers
    Assert.Equal(expected, answer.Verdict.ToString())
    Assert.Contains(reason, answer.Diagnostic.Found)
    Assert.Equal(0, report.Replayed)

[<Fact>]
let ``a rule that reaches code that is still to be written fails`` () =
    let report = (checker ()).Run(lower [ property "p : Int -> Bool\np n = Debug.todo \"later\"" ])
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Contains("later", answer.Diagnostic.Found)

[<Fact>]
let ``shrinking replays a smaller false argument`` () =
    let report = (checker ()).Run(lower [ property "p : Int -> Bool\np n = n == 0" ])
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Equal(Some "1", answer.Counterexample)
    Assert.Contains("returned False", answer.Diagnostic.Found)

[<Fact>]
let ``answers survive unrelated changes but not a changed dependency`` () =
    let checks = checker ()
    let a = property "import Other\np : Int -> Bool\np n = Other.f n == n"
    let b body = source "Other" ("module Other exposing (f)\nf : Int -> Int\nf n = " + body)
    let first = lower [ a; b "n" ]
    Assert.Equal(Checks.Verdict.Proved, (checks.Run first).Answers.Head.Verdict)
    Assert.Equal(1, (checks.Run first).Reused)
    let unrelated = lower [ a; b "n"; source "Unrelated" "module Unrelated exposing (x)\nx = 1" ]
    Assert.Equal(1, (checks.Run unrelated).Reused)
    let changed = checks.Run(lower [ a; b "n + 1" ])
    Assert.Equal(0, changed.Reused)
    Assert.Equal(Checks.Verdict.Refuted, changed.Answers.Head.Verdict)

[<Fact>]
let ``bounded multiplication preserves checked intermediate results`` () =
    let report =
        (checker ())
            .Run(lower [ property "p : Int -> Bool\np n = if n >= -100 && n <= 100 then n * 2 == n + n else True" ])
    let answer = Assert.Single report.Answers
    Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

/// Both Int extrema, values around them and ±100, and 256 random values.
let private differentialInputs () =
    let random = Random 913
    [ Int64.MinValue; Int64.MinValue + 1L; Int64.MaxValue; Int64.MaxValue - 1L; -101L; -100L; -1L; 0L; 1L; 100L; 101L ]
    @ [ for _ in 1..256 -> random.NextInt64(Int64.MinValue, Int64.MaxValue) ]

/// Elm's `//` at its edges: by 0, by -1 at the smallest Int, and truncation toward zero.
let private divisions = [
    yield "n // 0 == 0"
    yield "n // 1 == n"
    yield "if n == -9223372036854775808 then n // (-1) == n else True"
    yield "if n == -9223372036854775807 then n // (-1) == 9223372036854775807 else True"
    yield "n // n == 1"
    yield "if n /= 0 then n // n == 1 else True"
    // Both fault on 0, and their answers differ in sign.
    yield "modBy n 7 == modBy n 7"
    yield "remainderBy n 7 == remainderBy n 7"
    yield "modBy n -9223372036854775808 <= 0"
    yield "if n /= 0 then remainderBy n 7 >= 0 else True"
    yield "if n > 0 then modBy n (-7) >= 0 && modBy n (-7) < n else True"
    for c in [ -4; -1; 0; 1; 3 ] do
        let literal = if c < 0 then $"({c})" else string c
        yield $"modBy {literal} n >= 0"
        yield $"modBy {literal} n <= 0"
        yield $"remainderBy {literal} n >= 0"
        yield $"modBy {literal} n == remainderBy {literal} n"
        yield $"if n >= 0 then remainderBy {literal} n < 4 else True"
        yield $"n // {literal} <= n"
        yield $"if n >= 0 then n // {literal} <= n else True"
        yield $"if n >= 0 then n // {literal} >= 0 else True"
        yield $"{literal} // n == 0"
]

/// The expressions the model is compared with compiled code on: every modelled primitive must appear in one.
let private differentialExpressions () =
    divisions
    @ [
        yield "n + 0 == n"
        yield "n - 0 == n"
        yield "n * 1 == n"
        yield "n * 0 == 0"
        yield "if n == -9223372036854775808 then n * (-1) == n else True"
        yield "if n == 9223372036854775807 then n * 2 == n else True"
        yield "if n == -9223372036854775808 then -n == n else True"
        yield "if n == 9223372036854775807 then n + 1 == n else True"
        // The Boolean primitives and (::) as functions, so the kernel version runs rather than a branch.
        yield "not (n < 0) == (n >= 0)"
        yield "not (n < 0) == (n > 0)"
        yield "xor (n > 0) (n < 0) == (n /= 0)"
        yield "xor (n > 0) (n >= 0) == (n == 0)"
        yield "List.foldl (&&) True [ n > 0, n < 10 ] == (n > 0 && n < 10)"
        yield "List.foldl (&&) True [ n > 0, n < 10 ] == (n > 0)"
        yield "List.foldl (||) False [ n > 0, n < 0 ] == (n /= 0)"
        yield "List.foldl (||) False [ n > 0, n < 0 ] == (n > 0)"
        yield "List.foldr (::) [] [ n ] == [ n ]"
        yield "List.foldr (::) [] [ n, 0 ] == [ 0, n ]"
        for c in [ -4; -1; 0; 1; 3 ] do
            let literal = if c < 0 then $"({c})" else string c
            yield $"if n >= -100 && n <= 100 then n + {literal} - {literal} == n else True"
            yield $"if n >= -100 && n <= 100 then n * {literal} == {literal} * n else True"
            yield $"n + {literal} > n"
            yield $"n - {literal} < n"
            yield $"n == {literal}"
    ]

/// Every primitive the prover models exactly is in the expressions compared with compiled code, so no trusted model
/// goes untested against the runtime. The list comes from the prover's own table.
[<Fact>]
let ``every modelled primitive is compared with compiled execution`` () =
    let expressions = differentialExpressions ()
    let text =
        expressions
        |> List.mapi (fun index expression -> $"p{index} : Int -> Bool\np{index} n = {expression}")
        |> String.concat "\n"
    let modules = lower [ property text ]
    let definitions =
        modules.Values
        |> Seq.collect (fun item -> item.Definitions |> List.collect snd)
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq
    let used = Collections.Generic.HashSet<string>()
    // A primitive is used directly, or through the elm/core function that only forwards to it (`+` is Basics.add).
    let rec walk follow (item: Expr) =
        match item.Form with
        | Form.External(view, _) -> used.Add view |> ignore
        | Form.Global(name, _) when follow ->
            definitions |> Map.tryFind name |> Option.iter (fun definition -> walk false definition.Body)
        | _ -> ()
        Exprs.children item.Form |> List.iter (walk follow)
    for _, properties in modules[appModule "Properties"].Definitions do
        for definition in properties do
            walk true definition.Body
    let missing = [
        for entry in ChecksPrimitives.entries do
            // Nothing is said about which value the AnyResult functions give; AnyResultTests has the rest.
            let isExact =
                entry.Operation <> ChecksPrimitives.Operation.SamplingOnly
                && entry.Operation <> ChecksPrimitives.Operation.AnyResult
            if isExact && not (used.Contains entry.View) then entry.View
    ]
    Assert.Empty missing

[<Fact>]
let ``random function-argument programs never prove a compiled counterexample`` () =
    let cores = [
        fun k -> $"f colour == f colour || x /= {k}"
        fun k -> $"(if b then f Red == f Red else f Green == f Green) || x /= {k}"
        fun k -> $"first == first && (x == x || f colour == f colour)"
        fun k -> $"inner == inner && (f colour == first || x /= {k})"
        fun k -> $"f colour == first || x /= {k}"
        fun k -> $"if b then f Red == first else f Green == first || x /= {k}"
    ]
    let concretes = [ "0"; "1"; "if c == Red then 0 else 1"; "if c == Red then 1 else 0" ]
    let mutable compared, proved = 0, 0
    for k in [ 0; 1; 2; 3; 5; 7 ] do
        for core in cores do
            let body = core k
            let solver = {
                source
                    "Fuzz"
                    ("module Fuzz exposing (p)\ntype Colour = Red | Green\np : (Colour -> Int) -> Bool -> Int -> Bool\np f b x =\n    let\n        colour = if b then Red else Green\n        first = f Red\n        inner = if b then f colour else 0\n    in\n    "
                     + body) with
                    Path = "checks/Fuzz.elm"
            }
            let modules = lower [ solver ]
            let definitions =
                modules |> Map.values |> Seq.collect Definitions.ofModule |> Seq.map (fun d -> d.Name, d) |> Map.ofSeq
            let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun t -> t.Name, t) |> Map.ofSeq
            let root = definitions[{ Module = appModule "Fuzz"; Name = "p" }]
            let plan = ChecksInput.make types (fst (Arrows.split root.Body.Type)) |> Result.defaultWith failwith
            let diagram = ChecksSymbolic.solve (ChecksTranslate.context definitions) 30000 root plan (fun () -> false)
            let z3 =
                ChecksZ3.solve
                    (ChecksTranslate.context definitions)
                    { Path = ChecksZ3.findZ3 ((TestSurroundings.current ()).Z3); Timeout = 2000 }
                    root
                    plan
            if diagram = ChecksOutcome.Valid || z3 = ChecksOutcome.Valid then
                proved <- proved + 1
                for concrete in concretes do
                    let verify =
                        source
                            "Verify"
                            ("module Verify exposing (q)\ntype Colour = Red | Green\nq : Bool -> Int -> Bool\nq b x =\n    let\n        f = \\c -> "
                             + concrete
                             + "\n        colour = if b then Red else Green\n        first = f Red\n        inner = if b then f colour else 0\n    in\n    "
                             + body)
                    let modules = lower [ verify ]
                    let roots = [
                        for KeyValue(id, item) in modules do
                            if id.Package = "app" then
                                for _, members in item.Definitions do
                                    for definition in members -> definition.Name
                    ]
                    let running =
                        Generated.Running(Generated.image (Bootstrap.contents catalog.Value) modules roots |> verified)
                    try
                        running.Start()
                        let q =
                            running.Assembly.GetType("Verify").GetMethod("q").CreateDelegate<Func<bool, int64, bool>>()
                        for b in [ false; true ] do
                            for x in -2 .. 8 do
                                let holds = q.Invoke(b, int64 x)
                                Assert.True(holds, $"proved {body} but {concrete} fails at b={b} x={x}")
                    finally
                        running.Context.Unload()
            compared <- compared + 1
    printfn "M12 differential: %d programs, %d proved and exhaustively replayed" compared proved
    Assert.True(proved >= 9, $"only {proved} proved programs")
    Assert.True(compared >= 36, $"only {compared} programs compared")

[<Fact>]
let ``a fault in an eager property is replayed without poisoning other checks`` () =
    let report = (checker ()).Run(lower [ property "good = True\nbad = 9223372036854775807 + 1 == 0" ])
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "good")
    let bad = report.Answers |> List.find (fun a -> a.Property.Name = "bad")
    Assert.True(good.Verdict = Checks.Verdict.Proved, good.Diagnostic.Found)
    Assert.True(bad.Verdict = Checks.Verdict.Refuted, bad.Diagnostic.Found)
    Assert.Contains("F001", bad.Diagnostic.Found)
    Assert.Equal(1, report.Replayed)

[<Fact>]
let ``a proposed counterexample that does not reproduce is a prover bug not a refutation`` () =
    let modules = lower [ property "p : Int -> Bool\np n = n == n" ]
    let owner = modules[appModule "Properties"]
    let definition = owner.Definitions |> List.collect snd |> List.find (fun d -> d.Name.Name = "p")
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun t -> t.Name, t) |> Map.ofSeq
    let plan = ChecksInput.make types [ ChecksInput.intType ] |> Result.defaultWith failwith
    let answer = Checks.confirm (fun _ -> None) owner definition plan [| 42L |]
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Equal(None, answer.Counterexample)
    Assert.Contains("prover bug", answer.Diagnostic.Found)
    Assert.Contains("did not reproduce", answer.Diagnostic.Found)

[<Fact>]
let ``unknown diagnostics have stable complete text and structured locations`` () =
    let report = (checker ()).Run(lower [ property "p : a -> Bool\np x = x == x" ])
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
let ``replacing a primitive implementation disables its trusted model`` () =
    let library = {
        Generated.library with
            Functions =
                Generated.library.Functions.Add(
                    "Elm.Kernel.Basics.add",
                    Generated.library.Functions["Elm.Kernel.Basics.sub"]
                )
    }
    let checks = Checks.Checker(library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
    let answer = (checks.Run(lower [ property "p : Int -> Bool\np n = n + 0 == n" ])).Answers |> Assert.Single
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("foreign", answer.Diagnostic.Found)

[<Fact>]
let ``unused eager foreign code never runs during a pure check`` () =
    let report =
        (checker ()).Run(lower [ property "ignored = Debug.todo \"must not run\" + 1\np : Int -> Bool\np n = n == n" ])
    Assert.True(report.Answers.Head.Verdict = Checks.Verdict.Proved, report.Answers.Head.Diagnostic.Found)

[<Fact>]
let ``two Int inputs use all bits and preserve strict argument faults`` () =
    let report =
        (checker ())
            .Run(
                lower [
                    property
                        """good : Int -> Int -> Bool
good a b = a == b || a < b || a > b
strict : Int -> Bool
strict n = always True (n + 1)
"""
                ]
            )
    let good = report.Answers |> List.find (fun a -> a.Property.Name = "good")
    let strict = report.Answers |> List.find (fun a -> a.Property.Name = "strict")
    Assert.True(good.Verdict = Checks.Verdict.Proved, good.Diagnostic.Found)
    Assert.True(strict.Verdict = Checks.Verdict.Refuted, strict.Diagnostic.Found)

[<Fact>]
let ``base and one step preservation establish a finite state machine invariant`` () =
    let report =
        (checker ())
            .Run(
                lower [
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
            )
    Assert.Equal(3, report.Answers.Length)
    // valid itself is exposed, so it is also checked over all states and correctly refuted.
    let valid = report.Answers |> List.find (fun a -> a.Property.Name = "valid")
    Assert.True(valid.Verdict = Checks.Verdict.Refuted, Checks.text report)
    for name in [ "base"; "preserved" ] do
        let answer = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

[<Fact>]
let ``a changed type provider invalidates an answer without a value dependency`` () =
    let checks = checker ()
    let law = property "import Types exposing (Foo(..))\np : Foo -> Bool\np value = value == A"
    let types cases = source "Types" ("module Types exposing (Foo(..))\ntype Foo = " + cases)
    Assert.Equal(Checks.Verdict.Proved, (checks.Run(lower [ law; types "A" ])).Answers.Head.Verdict)
    let changed = checks.Run(lower [ law; types "A | B" ])
    Assert.Equal(0, changed.Reused)
    Assert.Equal(Checks.Verdict.Refuted, changed.Answers.Head.Verdict)
    Assert.Equal(Some "B", changed.Answers.Head.Counterexample)

[<Fact>]
let ``a full request can replace a quick budget unknown`` () =
    let modules = lower [ property ("p : Int -> Bool\np n = (n" + String.replicate 80 " + 0" + ") == n") ]
    let checks = checker ()
    let quick = checks.Run(modules, quick = true)
    Assert.Equal(Checks.Verdict.Unknown, quick.Answers.Head.Verdict)
    Assert.Contains("quick request compilation-work budget", quick.Answers.Head.Diagnostic.Found)
    let full = checks.Run modules
    Assert.Equal(0, full.Reused)
    Assert.True(full.Answers.Head.Verdict = Checks.Verdict.Proved, full.Answers.Head.Diagnostic.Found)

[<Fact>]
let ``quick checks bound repeated evaluation but prove constant inputs without sampling`` () =
    let modules =
        lower [
            property (
                "identity : Int -> Int\nidentity number = number"
                + String.replicate 40 " + 0"
                + "\nvariable : Int -> Bool\nvariable number = identity number == identity number\n"
                + "constant : Bool\nconstant = identity 0 == identity 0\n"
            )
        ]
    let report = (quickChecker ()).Run(modules, quick = true)
    let variable = report.Answers |> List.find (fun answer -> answer.Property.Name = "variable")
    let constant = report.Answers |> List.find (fun answer -> answer.Property.Name = "constant")
    Assert.Equal(Checks.Verdict.Unknown, variable.Verdict)
    Assert.Contains("work budget", variable.Diagnostic.Found)
    Assert.True(constant.Verdict = Checks.Verdict.Proved, constant.Diagnostic.Found)
    Assert.Equal(0, constant.Samples)

[<Fact>]
let ``quick checks settle cheap laws before starting many isolated samplers`` () =
    let expensive =
        [
            for index in 0..15 ->
                $"costly{index} : Int -> Int -> Bool\ncostly{index} first second = List.all (\\value -> value >= 0) [ first, second ]\n"
        ]
        |> String.concat "\n"

    let modules =
        lower [
            property (
                "import List\n"
                + expensive
                + "zero : Bool\nzero = List.all (\\value -> value >= 0) []\n"
                + "small : Int -> Bool\nsmall number = List.all (\\value -> value >= 0) [ number ]\n"
            )
        ]

    let report = (quickChecker ()).Run(modules, quick = true)
    let small = report.Answers |> List.find (fun answer -> answer.Property.Name = "small")
    let zero = report.Answers |> List.find (fun answer -> answer.Property.Name = "zero")
    Assert.True(small.Verdict = Checks.Verdict.Refuted, small.Diagnostic.Found)
    Assert.True(zero.Verdict = Checks.Verdict.Proved, zero.Diagnostic.Found)
    Assert.True(report.Replayed > 0)

[<Fact>]
let ``resident checked snapshots keep property answers across edits`` () =
    let law = property "p : Int -> Bool\np n = n == n"
    let snapshot, reply = Session.empty catalog.Value |> Session.update 1L [ Session.Replace law ]
    let checks =
        Build.PropertySession(catalog.Value, [ typeof<DotElm.Core.Order>.Assembly ], TestSurroundings.current ())
    let run snapshot reply = checks.Run(snapshot, reply) |> Result.defaultWith (Diagnostics.text >> failwith)
    Assert.Equal(Checks.Verdict.Proved, (run snapshot reply).Answers.Head.Verdict)
    Assert.Equal(1, (run snapshot reply).Reused)
    let next, reply = snapshot |> Session.update 2L [ Session.Replace(property "p : Int -> Bool\np n = n /= n") ]
    let report = run next reply
    Assert.Equal(0, report.Reused)
    Assert.Equal(Checks.Verdict.Refuted, report.Answers.Head.Verdict)

let private gauge (name: string) body =
    source
        "Gauge"
        ($"module Gauge exposing (Gauge, make, bad, {name})\ntype Gauge = Gauge Int\ninvariant (Gauge n) -> n >= 0\n"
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
    let report = (checker ()).Run(lower [ gauge name body ])
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = name + "/Gauge.invariant1")
    Assert.True(
        (answer.Verdict = Checks.Verdict.Proved) = proved,
        sprintf "%A: %s" answer.Verdict answer.Diagnostic.Found
    )
    let maker = report.Answers |> List.find (fun answer -> answer.Property.Name = "make/Gauge.invariant1")
    Assert.Equal(Checks.Verdict.Proved, maker.Verdict)

[<Fact>]
let ``a z3 time-out is still checking in the quick tier and tested not proved in the full tier`` () =
    Assert.Equal(
        ChecksOutcome.Reason.QuickTimeBudget,
        ChecksOutcome.Reason.inTier true ChecksOutcome.Reason.SolverTimeout
    )
    Assert.Equal(
        ChecksOutcome.Reason.SolverTimeout,
        ChecksOutcome.Reason.inTier false ChecksOutcome.Reason.SolverTimeout
    )
    Assert.True(ChecksOutcome.Reason.isDeferred (ChecksOutcome.Reason.inTier true ChecksOutcome.Reason.SolverTimeout))

/// Elm's `//` as the runtime runs it: by 0 gives 0, the smallest Int by -1 faults, otherwise it truncates toward zero.
[<Theory>]
[<InlineData("p : Int -> Int -> Bool\np a b = if a >= 0 && b > 0 then a // b <= a else True", "Proved")>]
[<InlineData("p : Int -> Int -> Bool\np a b = a // b <= a", "Refuted")>]
[<InlineData("p : Int -> Bool\np a = a // (-1) /= 0 || a == 0", "Refuted")>]
let ``integer division is modelled exactly`` text expected =
    let report = (checker ()).Run(lower [ property text ])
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
    let report = (checker ()).Run(lower [ source "Recursive" text ])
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
    let report = (checker ()).Run(lower [ { source "Properties" text with Path = "checks/Properties.elm" } ])
    let answer = Assert.Single report.Answers
    match expected with
    | "NotProved" -> Assert.True(answer.Verdict <> Checks.Verdict.Proved, answer.Diagnostic.Found)
    | expected -> Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)

/// A count that may overflow stays unproved, and says why: the induction step breaks at `1 + depth parent`.
[<Fact>]
let ``a recursive count that may overflow says the induction step breaks`` () =
    let text = IO.File.ReadAllText(IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "recursion", "depth.elm"))
    let report = (checker ()).Run(lower [ source "Recursive" text ])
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
    let report = (checker ()).Run(lower [ source "Recursive" text ])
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
    let report = (checker ()).Run(lower [ source "Bst" (read tree); checks ])
    let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = "insert/Tree.invariant1")
    match expected with
    | "NotProved" -> Assert.True(answer.Verdict <> Checks.Verdict.Proved, answer.Diagnostic.Found)
    | expected ->
        Assert.True((answer.Verdict.ToString() = expected), answer.Diagnostic.Found)
        Assert.Contains("using the proved checks Lemmas.insertAbove, Lemmas.insertBelow", answer.Diagnostic.Found)
    if lemmas = "Loose" then
        let loose = report.Answers |> List.find (fun answer -> answer.Property.Name = "insertBelow")
        Assert.Equal(Checks.Verdict.Refuted, loose.Verdict)

/// An unproved rule of a recursive function suggests the lemma checks that would settle it, written out with the
/// function's and the predicates' own names, ready to complete with the condition under which each holds.
[<Fact>]
let ``an unproved tree rule suggests the lemma checks to write`` () =
    let text = IO.File.ReadAllText(IO.Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "trees", "search.elm"))
    let report = (checker ()).Run(lower [ source "Recursive" text ])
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

/// Tests of one module run one after the other. This one is long, so it has a module of its own.
module Compared =
    [<Theory>]
    [<InlineData(false)>]
    [<InlineData(true)>]
    let ``generated expressions agree with compiled execution including both Int extrema`` useZ3 =
        let expressions = differentialExpressions ()
        let text =
            expressions
            |> List.mapi (fun index expression -> $"p{index} : Int -> Bool\np{index} n = {expression}")
            |> String.concat "\n"
        let modules = lower [ property text ]
        let definitions =
            modules
            |> Map.values
            |> Seq.collect (fun item -> item.Definitions |> List.collect snd)
            |> Seq.map (fun d -> d.Name, d)
            |> Map.ofSeq
        let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun t -> t.Name, t) |> Map.ofSeq
        let plan = ChecksInput.make types [ ChecksInput.intType ] |> Result.defaultWith failwith
        let roots = [
            for index in 0 .. expressions.Length - 1 -> { Module = appModule "Properties"; Name = $"p{index}" }
        ]
        let running = Generated.Running(Generated.image (Bootstrap.contents catalog.Value) modules roots |> verified)
        try
            running.Start()
            let inputs = differentialInputs ()
            let mutable proved, refuted = 0, 0
            for name in roots do
                let run =
                    running.Assembly.GetType("Properties").GetMethod(name.Name).CreateDelegate<Func<int64, bool>>()
                let passes n =
                    try
                        run.Invoke n
                    with :? DotElm.ElmFault ->
                        false
                let outcome =
                    if useZ3 then
                        ChecksZ3.solve
                            (ChecksTranslate.context definitions)
                            { Path = ChecksZ3.findZ3 ((TestSurroundings.current ()).Z3); Timeout = 2000 }
                            definitions[name]
                            plan
                    else
                        ChecksSymbolic.solve
                            (ChecksTranslate.context definitions)
                            30000
                            definitions[name]
                            plan
                            (fun () -> false)
                match outcome with
                | ChecksOutcome.Valid ->
                    proved <- proved + 1
                    for n in inputs do
                        Assert.True(passes n, $"unsound proof: {name.Name} at {n}")
                | ChecksOutcome.Counterexample example ->
                    refuted <- refuted + 1
                    Assert.False(passes example[0], $"bad symbolic counterexample: {name.Name} at {example[0]}")
                | ChecksOutcome.Incomplete _ -> ()
            printfn
                "M9 differential: %d expressions, %d proved, %d refuted, %d compiled inputs per proof"
                expressions.Length
                proved
                refuted
                inputs.Length
            Assert.True(proved >= 12, $"only {proved} generated proofs")
            Assert.True(refuted >= 20, $"only {refuted} generated refutations")
        finally
            running.Context.Unload()
