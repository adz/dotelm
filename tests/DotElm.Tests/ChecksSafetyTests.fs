module DotElm.Tests.ChecksSafetyTests

open System
open System.IO
open System.Diagnostics
open DotElm.Compiler
open DotElm.Compiler.Core
open DotElm.Compiler.Checking
open DotElm.Tests.GenerateTests
open Xunit

[<Theory>]
[<InlineData("prove-attacks")>]
[<InlineData("prove-attacks2")>]
let ``adversarial laws cannot leak promises or turn nontermination into proofs`` (fixture: string) =
    let root = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", fixture)
    let files = [
        for name in [ "Score"; "Attacks" ] ->
            {
                GenerateTests.source name (File.ReadAllText(Path.Combine(root, name + ".elm"))) with
                    Path = (if name = "Attacks" then "checks/" else "src/") + name + ".elm"
            }
    ]
    let report =
        Checks
            .Checker(Generated.library, Bootstrap.contents GenerateTests.catalog.Value, TestSurroundings.current ())
            .Run(GenerateTests.lower files)
    let falseLaws =
        if fixture = "prove-attacks" then
            [
                "sameResultOnlyOnOnePath"
                "sameScoreOnlyOnOnePath"
                "constantSeenOnOnePath"
                "risingCallUnderNot"
                "roundTrip"
                "usesPing"
            ]
        else
            [ "twiceIsOnce"; "orderForgotten"; "guardedByItself"; "negativeStep"; "sameTree"; "promiseLeaks" ]
    for name in falseLaws do
        let answer = report.Answers |> List.find (fun answer -> answer.Property.Name = name)
        Assert.True(answer.Verdict <> Checks.Verdict.Proved, Checks.text report)
    if fixture = "prove-attacks" then
        let roundTrip = report.Answers |> List.find (fun answer -> answer.Property.Name = "roundTrip")
        Assert.Equal("Q004", roundTrip.Diagnostic.Code)
        Assert.DoesNotContain("prover bug", roundTrip.Diagnostic.Found)

let private property body = { source "Safety" ("module Safety exposing (..)\n" + body) with Path = "checks/Safety.elm" }
let private model text arguments =
    let modules = lower [ property text ]
    let definitions =
        modules
        |> Map.values
        |> Seq.collect (fun m -> m.Definitions |> List.collect snd)
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun t -> t.Name, t) |> Map.ofSeq
    let plan = ChecksInput.make types arguments |> Result.defaultWith failwith
    definitions, definitions[{ Module = appModule "Safety"; Name = "p" }], plan

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``value mediated recursion and explosive equality cannot kill or hang the checker`` explosive =
    let folder = Directory.CreateTempSubdirectory("dotelm-rules-safety-")
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "checks")) |> ignore
        let text =
            if not explosive then
                "module P exposing (p)\ntype Again = Again (Again -> Int)\ncall again = case again of\n    Again go -> go again\np : Int -> Bool\np n = n /= 5 || call (Again call) == n\n"
            else
                let bindings =
                    [
                        for prefix in [ "a"; "b" ] do
                            yield $"        {prefix}0 = Leaf n"
                            for i in 1..30 do
                                yield $"        {prefix}{i} = Node {prefix}{i - 1} {prefix}{i - 1}"
                    ]
                    |> String.concat "\n"
                $"module P exposing (p)\ntype Tree = Leaf Int | Node Tree Tree\np : Int -> Bool\np n =\n    let\n{bindings}\n    in\n    a30 == b30\n"
        File.WriteAllText(Path.Combine(folder.FullName, "checks/P.elm"), text)
        let binary =
            Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../../src/DotElm.Cli/bin/Debug/net10.0/dotelm"))
        let start = ProcessStartInfo(binary)
        for arg in [ "prove"; "--full"; "--project"; folder.FullName ] do
            start.ArgumentList.Add arg
        start.RedirectStandardOutput <- true
        start.RedirectStandardError <- true
        start.Environment["COMPlus_DbgEnableMiniDump"] <- "0"
        use child = Process.Start start
        let output = child.StandardOutput.ReadToEndAsync()
        let errors = child.StandardError.ReadToEndAsync()
        let finished = child.WaitForExit 10000
        if not finished then
            child.Kill(true)
            child.WaitForExit()
        Assert.True(finished, "value-mediated recursion hung the checker")
        Assert.Equal(1, child.ExitCode)
        // The equality is stopped before a single case ends.
        Assert.Contains((if explosive then "not checked" else "not proved"), output.Result)
        Assert.DoesNotContain("Stack overflow", errors.Result)
    finally
        Directory.Delete(folder.FullName, true)

[<Fact>]
let ``nested finite instances of one generic type are not recursive`` () =
    let report =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(lower [ property "p : Maybe (Int, Maybe Int) -> Bool\np value = value == value" ])
    let answer = Assert.Single report.Answers
    Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

[<Fact>]
let ``z3 shares repeated arithmetic rather than exponentially expanding text`` () =
    let bindings = [ for i in 1..30 -> $"            a{i} = a{i - 1} - a{i - 1} + a{i - 1}" ] |> String.concat "\n"
    let definitions, root, plan =
        model
            ($"p : Int -> Int -> Bool\np x y =\n    if x > 1 && y > 1 && x < 5000 && y < 5000 then\n        let\n            a0 = x * y\n{bindings}\n        in\n        a30 == y * x\n    else\n        True")
            [ ChecksInput.intType; ChecksInput.intType ]
    let result =
        ChecksZ3.solve
            (ChecksTranslate.context definitions)
            { Path = ChecksZ3.findZ3 ((TestSurroundings.current ()).Z3); Timeout = 2000 }
            root
            plan
    Assert.True((result = ChecksOutcome.Valid), $"{result}")

[<Fact>]
let ``structurally decreasing list helpers receive an explicitly bounded answer`` () =
    let report =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(
                lower [ property "p : List Int -> Bool\np xs = List.length (List.map (\\x -> x) xs) == List.length xs" ]
            )
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("bounded", answer.Diagnostic.Found)
    Assert.True(answer.Samples > 0)

[<Fact>]
let ``self recursive laws prove by structural and nonnegative Int induction`` () =
    let modules =
        lower [
            property
                """type Tree = Leaf Int | Branch Tree Tree
listLaw : List Int -> Bool
listLaw xs =
    case xs of
        [] -> True
        h :: t -> h == h && listLaw t
treeLaw : Tree -> Bool
treeLaw tree =
    case tree of
        Leaf n -> n == n
        Branch left right -> treeLaw left && treeLaw right
countdown : Int -> Bool
countdown n = if n <= 0 then True else countdown (n - 1)
"""
        ]
    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run modules
    for name in [ "listLaw"; "treeLaw"; "countdown" ] do
        let answer = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)
        Assert.Contains("induction", answer.Diagnostic.Found)

[<Fact>]
let ``induction never turns an unreachable step candidate into a program failure`` () =
    let modules =
        lower [
            property
                """bounded : List Int -> Bool
bounded xs =
    case xs of
        [] -> True
        h :: t -> h >= 0 && bounded t
overflow : List Int -> Bool
overflow xs =
    case xs of
        [] -> True
        h :: t -> h + 1 > h && overflow t
"""
        ]
    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run modules
    Assert.All(
        report.Answers,
        fun a ->
            Assert.Equal(Checks.Verdict.Refuted, a.Verdict)
            Assert.True(a.Counterexample.IsSome)
            Assert.Contains("compiled", a.Diagnostic.Found.Replace("F001:", "compiled F001:"))
    )

[<Fact>]
let ``a failed ranking obligation is unknown rather than a false program counterexample`` () =
    let modules = lower [ property "p : Int -> Bool\np n = if n >= 0 then True else p (n + 1)" ]
    let answer =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(modules)
            .Answers
        |> Assert.Single
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.True(answer.Counterexample.IsNone)

let private proveInductionBy clock text =
    let modules = lower [ property text ]
    let definitions =
        modules
        |> Map.values
        |> Seq.collect (fun m -> m.Definitions |> List.collect snd)
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun t -> t.Name, t) |> Map.ofSeq
    let root = definitions[{ Module = appModule "Safety"; Name = "p" }]
    let z3 = { ChecksZ3.Z3.Path = ChecksZ3.findZ3 ((TestSurroundings.current ()).Z3); ChecksZ3.Z3.Timeout = 2000 }
    let context = { ChecksTranslate.context definitions with Types = types; Clock = clock }
    ChecksInduction.prove context z3 None root
let private proveInduction = proveInductionBy Elapsed.live

/// Each look at the second clock is a minute later, which is longer than any proof may take.
[<Fact>]
let ``a proof by induction ends by the clock that it is given`` () =
    let rule = "p : List Int -> Bool\np items = case items of\n    [] -> True\n    _ :: rest -> p rest"
    let mutable time = 0L
    let hasty () =
        time <- time + 60000L
        time
    Assert.True((proveInductionBy (fun () -> 0L) rule).IsSome)
    Assert.Equal(None, proveInductionBy hasty rule)

[<Fact>]
let ``a recursive call that is not smaller makes the step fail rather than count as true under not`` () =
    Assert.Equal(None, proveInduction "p : Int -> Bool\np n = n >= 987655613 || n < 987655612 || not (p (n + 1))")

[<Fact>]
let ``induction is refused when a reachable helper calls the root again`` () =
    let result =
        proveInduction
            """p : Int -> Bool
p n = n <= 0 || (p (n - 1) && back n)
back : Int -> Bool
back n = n /= 5 || p 6
    """
    Assert.True(result.IsNone, sprintf "result=%A" result)

[<Fact>]
let ``function inputs are extensional arbitrary functions and failures show compiled Elm lambdas`` () =
    let modules =
        lower [
            property
                """same : (Int -> Int) -> Int -> Bool
same f n = f n == f n
congruent : (Int -> Int) -> Int -> Int -> Bool
congruent f n m = if n == m then f n == f m else True
notConstant : (Int -> Int) -> Int -> Int -> Bool
notConstant f n m = f n == f m
clamped : (Int -> Int) -> Int -> Bool
clamped f n = max 0 (f n) >= 0
notAlwaysPositive : (Int -> Int) -> Int -> Bool
notAlwaysPositive f n = f n > 0
"""
        ]
    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run modules
    for name in [ "same"; "congruent"; "clamped" ] do
        let answer = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)
        Assert.Contains("function", answer.Diagnostic.Found)
    for name in [ "notAlwaysPositive"; "notConstant" ] do
        let failed = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(failed.Verdict = Checks.Verdict.Refuted, Checks.text report)
        Assert.Contains("\\", failed.Counterexample.Value)
        Assert.Contains("compiled", failed.Diagnostic.Found)

[<Fact>]
let ``an expired quick tier says time and the full tier replaces it`` () =
    let mutable calls = 0
    let clock () =
        calls <- calls + 1
        if calls = 1 then 0L else 851L
    let checker =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current (), clock = clock)
    let modules = lower [ property "p : Int -> Bool\np n = n == n" ]
    let quick = checker.Run(modules, quick = true)
    Assert.Equal(Checks.Verdict.Unknown, quick.Answers.Head.Verdict)
    Assert.Equal("Q005", quick.Answers.Head.Diagnostic.Code)
    Assert.Equal(Some ChecksOutcome.Reason.QuickTimeBudget, quick.Answers.Head.Reason)
    Assert.Contains("time budget exhausted", quick.Answers.Head.Diagnostic.Found)
    let full = checker.Run modules
    Assert.Equal(Checks.Verdict.Proved, full.Answers.Head.Verdict)
    Assert.Equal(0, full.Reused)

[<Fact>]
let ``account rules settle in full checks and quick unknowns identify their budget`` () =
    let account =
        source "Account" (File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/account/Account.elm")))
    let rules = {
        source "Rules" (File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/account/Properties.elm"))) with
            Path = "checks/Rules.elm"
    }
    let modules = lower [ account; rules ]
    let checker = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
    let quick = checker.Run(modules, quick = true)
    let full = checker.Run modules
    for name in [ "trueWithdrawKeeps"; "trueDepositKeeps"; "trueUpdateButRaise"; "trueSwap" ] do
        let answer = full.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(answer.Verdict = Checks.Verdict.Proved, name + ": " + answer.Diagnostic.Found)
    for answer in full.Answers do
        if answer.Property.Name.StartsWith "false" && answer.Property.Name <> "falseShort" then
            Assert.True(answer.Verdict = Checks.Verdict.Refuted, answer.Property.Name + ": " + answer.Diagnostic.Found)
            Assert.True(answer.Counterexample.IsSome)
    for answer in quick.Answers do
        if
            answer.Verdict = Checks.Verdict.Unknown
            && not (List.contains answer.Property.Name [ "notProvableListSum"; "falseShort" ])
        then
            Assert.True(
                answer.Diagnostic.Found.Contains("budget") || answer.Diagnostic.Found.Contains("time limit"),
                answer.Diagnostic.Found
            )

[<Fact>]
let ``different opaque evaluations do not prove disequality in either solver`` () =
    let definitions, root, plan =
        model "import Platform.Cmd exposing (Cmd)\np : Int -> Bool\np n = Cmd.batch [] /= Cmd.batch []" [
            ChecksInput.intType
        ]
    let opaque = Set.singleton { Module = { Package = "elm/core@1.0.5"; Name = [ "Platform"; "Cmd" ] }; Name = "Cmd" }
    let reviewed = Generated.library.Functions |> Map.keys |> Set.ofSeq
    let context = { ChecksTranslate.context definitions with Reviewed = reviewed; Opaque = opaque }
    match ChecksSymbolic.solve context 30000 root plan (fun () -> false) with
    | ChecksOutcome.Incomplete(_, _, reason) -> Assert.Contains("opaque", ChecksOutcome.Reason.text reason)
    | other -> failwithf "different opaque values have unestablished equality: %A" other
    match
        ChecksZ3.solve context { Path = ChecksZ3.findZ3 ((TestSurroundings.current ()).Z3); Timeout = 2000 } root plan
    with
    | ChecksOutcome.Incomplete(_, _, reason) -> Assert.Contains("opaque", ChecksOutcome.Reason.text reason)
    | other -> failwithf "different opaque values have unestablished equality: %A" other
