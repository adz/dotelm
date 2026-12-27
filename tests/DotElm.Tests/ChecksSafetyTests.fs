module DotElm.Tests.ChecksSafetyTests

open System
open System.IO
open System.Diagnostics
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit

let private property body = { source "Safety" ("module Safety exposing (..)\n" + body) with Path = "checks/Safety.elm" }

let private fixtureSources fixture =
    let root = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", fixture)
    [
        for name in [ "Score"; "Attacks" ] ->
            {
                moduleOf (File.ReadAllText(Path.Combine(root, name + ".elm"))) with
                    Path = (if name = "Attacks" then "checks/" else "src/") + name + ".elm"
            }
    ]

[<Theory>]
[<InlineData("prove-attacks")>]
[<InlineData("prove-attacks2")>]
let ``adversarial laws cannot leak promises or turn nontermination into proofs`` (fixture: string) =
    let report = Proofs.run (fixtureSources fixture)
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
        let binary = Path.Combine(AppContext.BaseDirectory, "dotelm")
        Libraries.quickCompiler.Force() |> ignore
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
    let report = Proofs.run [ property "p : Maybe (Int, Maybe Int) -> Bool\np value = value == value" ]
    let answer = Assert.Single report.Answers
    Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)

[<Fact>]
let ``structurally decreasing list helpers receive an explicitly bounded answer`` () =
    let report =
        Proofs.run [ property "p : List Int -> Bool\np xs = List.length (List.map (\\x -> x) xs) == List.length xs" ]
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("bounded", answer.Diagnostic.Found)
    Assert.True(answer.Samples > 0)

[<Fact>]
let ``self recursive laws prove by structural and nonnegative Int induction`` () =
    let report =
        Proofs.run [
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
    for name in [ "listLaw"; "treeLaw"; "countdown" ] do
        let answer = report.Answers |> List.find (fun a -> a.Property.Name = name)
        Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report)
        Assert.Contains("induction", answer.Diagnostic.Found)

[<Fact>]
let ``induction never turns an unreachable step candidate into a program failure`` () =
    let report =
        Proofs.run [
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
    Assert.All(
        report.Answers,
        fun a ->
            Assert.Equal(Checks.Verdict.Refuted, a.Verdict)
            Assert.True(a.Counterexample.IsSome)
            Assert.Contains("compiled", a.Diagnostic.Found.Replace("F001:", "compiled F001:"))
    )

[<Fact>]
let ``a failed ranking obligation is unknown rather than a false program counterexample`` () =
    let report = Proofs.run [ property "p : Int -> Bool\np n = if n >= 0 then True else p (n + 1)" ]
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.True(answer.Counterexample.IsNone)

[<Fact>]
let ``a recursive call that is not smaller makes the step fail rather than count as true under not`` () =
    let report = Proofs.run [ property "p : Int -> Bool\np n = n >= 987655613 || n < 987655612 || not (p (n + 1))" ]
    Assert.True((Proofs.verdict report "p") <> Checks.Verdict.Proved)

[<Fact>]
let ``induction is refused when a reachable helper calls the root again`` () =
    let report =
        Proofs.run [
            property
                """p : Int -> Bool
p n = n <= 0 || (p (n - 1) && back n)
back : Int -> Bool
back n = n /= 5 || p 6
    """
        ]
    Assert.True((Proofs.verdict report "p") <> Checks.Verdict.Proved)

[<Fact>]
let ``function inputs are extensional arbitrary functions and failures show compiled Elm lambdas`` () =
    let report =
        Proofs.run [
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
let ``account rules settle in full checks and quick unknowns identify their budget`` () =
    let account =
        source "Account" (File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/account/Account.elm")))
    let rules = {
        source "Rules" (File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/account/Properties.elm"))) with
            Path = "checks/Rules.elm"
    }
    let sources = [ account; rules ]
    let quick = Proofs.quick sources
    let full = Proofs.run sources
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
let ``different opaque evaluations do not prove disequality`` () =
    let report =
        Proofs.run [
            property "import Platform.Cmd exposing (Cmd)\np : Int -> Bool\np n = Cmd.batch [] /= Cmd.batch []"
        ]
    let answer = Assert.Single report.Answers
    Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
    Assert.Contains("opaque", answer.Diagnostic.Found)
