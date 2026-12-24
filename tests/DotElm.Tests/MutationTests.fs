module DotElm.Tests.MutationTests

open System.IO
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.GenerateTests
open Xunit

let private sample () =
    let folder = Path.Combine(__SOURCE_DIRECTORY__, "fixtures/mutation/sample")
    Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories)
    |> Array.sort
    |> Array.map (fun path -> {
        Libraries.moduleOf (File.ReadAllText path) with
            Path = Path.GetRelativePath(folder, path)
    })
    |> List.ofArray

let private run count full sources =
    MutationTesting.run
        catalog.Value
        Generated.library
        None
        sources
        { MutationTesting.defaults with Count = count; Full = full }
        (TestSurroundings.current ())
    |> Result.defaultWith failwith

[<Fact>]
let ``syntax mutations include claims and every required mutation kind`` () =
    let changes = sample () |> List.collect (fun file -> Mutations.generate file.Text)
    for kind in
        [
            "comparison"
            "literal-bound"
            "boolean-swap"
            "drop-conjunct"
            "add-conjunct"
            "arithmetic-swap"
            "arithmetic-bound"
            "branch-swap"
            "argument-swap"
            "case-result"
            "remove-guard"
            "record-field"
            "remove-error-check"
        ] do
        Assert.True(changes |> List.exists (fun change -> change.Kind = kind), "Missing mutation kind: " + kind)
    Assert.Contains(changes, fun change -> change.Source.Contains("ensures (result > 0)"))
    Assert.Contains(changes, fun change -> change.Source.Contains("requires (count > 0)"))
    Assert.Contains(changes, fun change -> change.Source.Contains("invariant (Counter count) -> (count > 0)"))
    let inputs = sample () |> List.collect (fun file -> Mutations.possible file.Text) |> List.indexed
    let select () =
        Mutations.spread (fun _ -> "sample") 42 50 inputs
        |> List.choose (fun (index, change) -> change.Make() |> Option.map (fun change -> index, change.Source))
    Assert.Equal<(int * string) list>(select (), select ())

[<Fact>]
let ``recursive argument encodings share their constructor choice`` () =
    let modules =
        lower [
            {
                source
                    "Encoding"
                    """module Encoding exposing (..)
type Tree = Empty | Node Tree Int Tree
law : Tree -> Tree -> Bool
law first second = first == second""" with
                    Path = "checks/Encoding.elm"
            }
        ]
    let types =
        modules
        |> Map.values
        |> Seq.collect _.Types
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq
    let kind = Type.Named({ Module = appModule "Encoding"; Name = "Tree" }, [])
    let plan = ChecksInput.makeSampled types [ kind; kind ] 3 |> Result.defaultWith failwith
    let example = "(Node Empty 0 Empty) (Node Empty (-1) (Node Empty 0 Empty))"
    let words =
        MutationReplay.counterexampleWords plan example
        |> Option.defaultWith (fun () -> failwith "counterexample was not encoded")
    Assert.Equal(example, ChecksInput.show plan words)

[<Fact>]
let ``compiled audit detects a planted false proof and a false counterexample`` () =
    let modules =
        lower [
            {
                source
                    "Oracle"
                    """module Oracle exposing (..)
falseLaw : Int -> Bool
falseLaw number = number > 0
trueLaw : Int -> Bool
trueLaw number = number == number""" with
                    Path = "checks/Oracle.elm"
            }
        ]
    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run modules
    let answers =
        report.Answers
        |> List.map (fun answer ->
            if answer.Property.Name = "falseLaw" then
                { answer with Verdict = Checks.Verdict.Proved }
            else
                { answer with Verdict = Checks.Verdict.Refuted; Counterexample = Some "0" })
    let results =
        MutationReplay.audit
            Generated.library
            (Bootstrap.contents catalog.Value)
            modules
            { report with Answers = answers }
            217
            "full"
            (TestSurroundings.current ())
    Assert.Contains(results, fun result -> result.Property = "Oracle.falseLaw" && result.Failure.IsSome)
    Assert.Contains(results, fun result -> result.Property = "Oracle.trueLaw" && result.Reproduced = Some false)

/// A rule that was not proved before the change says as little after it, and must not hide what nothing notices.
[<Fact>]
let ``a rule that is not proved does not hide the changes that nothing notices`` () =
    let report =
        run 20 false [
            source
                "Open"
                """module Open exposing (hard, capped)
hard : Int -> Int
hard n =
    ensures result == n ^ 1
    n
capped : Int -> Int
capped n =
    if n > 10 then 10 else n"""
        ]
    let ofCapped = report.Mutants |> List.filter (fun mutant -> mutant.Line = 8)
    Assert.Contains(ofCapped, fun mutant -> mutant.Outcome = "MISSED")
    Assert.DoesNotContain(ofCapped, fun mutant -> mutant.Outcome = "SURVIVED-UNKNOWN")

let private queue =
    source
        "Queue"
        """module Queue exposing (Action(..), Event(..), State(..), next, nobodyIsForgotten)
type State = Idle | Holding Int
type Event = Asked Int | Ready | Gone Int
type Action = Answer Int | Refuse Int | Log
next : Event -> State -> ( State, List Action )
next event state =
    case ( event, state ) of
        ( Asked who, Idle ) -> ( Holding who, [ Log ] )
        ( Asked who, _ ) -> ( state, [ Refuse who ] )
        ( Ready, Holding who ) -> ( Idle, [ Answer who, Log ] )
        ( Gone gone, Holding who ) -> if gone == who then ( Idle, [] ) else ( state, [] )
        _ -> ( state, [] )
nobodyIsForgotten : Int -> Event -> State -> Bool
nobodyIsForgotten who event state =
    let
        ( after, actions ) = next event state
    in
    if event == Gone who then
        waiting who after == 0 && ended who actions == 0
    else
        waiting who state + asks who event == waiting who after + ended who actions
waiting : Int -> State -> Int
waiting who state =
    case state of
        Idle -> 0
        Holding held -> one (held == who)
asks : Int -> Event -> Int
asks who event =
    case event of
        Asked new -> one (new == who)
        _ -> 0
ended : Int -> List Action -> Int
ended who actions =
    case actions of
        [] -> 0
        action :: rest -> ends who action + ended who rest
ends : Int -> Action -> Int
ends who action =
    case action of
        Answer answered -> one (answered == who)
        Refuse refused -> one (refused == who)
        Log -> 0
one : Bool -> Int
one yes = if yes then 1 else 0"""

/// A quick proof has little time and work. What it leaves open is no reason to say that nothing notices a change.
[<Fact>]
let ``a rule that only a full proof decides still notices changes`` () =
    let report =
        MutationTesting.run
            catalog.Value
            Generated.library
            None
            [ { queue with Path = "checks/Queue.elm" } ]
            { MutationTesting.defaults with Count = 40; Audit = false }
            (TestSurroundings.current ())
        |> Result.defaultWith failwith
    // Whoever hangs up would be kept waiting, which the rule forbids.
    let kept = report.Mutants |> List.filter (fun mutant -> mutant.After = "((gone == who) && False)")
    Assert.NotEmpty kept
    Assert.All(kept, fun mutant -> Assert.Equal("KILLED", mutant.Outcome))

[<Fact>]
let ``changed results that satisfy weak conditions are missed rather than equivalent`` () =
    let report =
        run 20 true [
            source
                "Weak"
                """module Weak exposing (value)
value : Int
value =
    ensures result >= 0
    1"""
        ]
    let missed = report.Mutants |> List.filter (fun mutant -> mutant.Outcome = "MISSED")
    Assert.NotEmpty missed
    Assert.All(
        missed,
        fun mutant -> Assert.Contains(mutant.Audits, fun audit -> audit.Tier = "difference" && audit.Failure.IsSome)
    )
    Assert.Contains("conditions too weak", MutationTesting.text report)

[<Fact>]
let ``a difference outside requires is not a missed condition`` () =
    let original =
        lower [
            source
                "Guarded"
                """module Guarded exposing (value)
value : Int -> Int
value number =
    requires number >= 0
    ensures result == number
    number"""
        ]
    let changed =
        lower [
            source
                "Guarded"
                """module Guarded exposing (value)
value : Int -> Int
value number =
    requires number >= 0
    ensures result == number
    if number < 0 then 0 else number"""
        ]
    let differences =
        MutationValues.compare
            Generated.library
            (Bootstrap.contents catalog.Value)
            (Set.singleton (appModule "Guarded"))
            original
            changed
            217
            (TestSurroundings.current ())
    Assert.NotEmpty differences
    Assert.All(differences, fun audit -> Assert.True(audit.Failure.IsNone, sprintf "%A" audit))

/// The unrelated function moves down a line, which is not a change of what it does.
[<Fact>]
let ``only functions that a change can reach are compared`` () =
    let program body =
        lower [
            source
                "Reach"
                $"""module Reach exposing (changed, caller, unrelated)
changed : Int -> Int
changed number =
    {body}
caller : Int -> Int
caller number = changed number
unrelated : Int -> Int
unrelated number = number"""
        ]
    let differences =
        MutationValues.compare
            Generated.library
            (Bootstrap.contents catalog.Value)
            (Set.singleton (appModule "Reach"))
            (program "number")
            (program "if number < 0 then\n        0\n    else\n        number")
            217
            (TestSurroundings.current ())
    let compared = differences |> List.map (fun audit -> audit.Property.Substring(audit.Property.IndexOf '/' + 1))
    Assert.Equal<string list>([ "caller"; "changed" ], List.sort compared)
    Assert.All(differences, fun audit -> Assert.True(audit.Failure.IsSome, sprintf "%A" audit))

/// At any other number both do the same, and no random number is likely to be this one.
[<Fact>]
let ``numbers in the code are tried when it is compared`` () =
    let program limit =
        let text = $"module Limit exposing (allowed)\nallowed : Int -> Int\nallowed n = if n <= {limit} then 1 else 0"
        lower [ source "Limit" text ]
    let differences =
        MutationValues.compare
            Generated.library
            (Bootstrap.contents catalog.Value)
            (Set.singleton (appModule "Limit"))
            (program 73192)
            (program 73191)
            217
            (TestSurroundings.current ())
    Assert.Contains("73192", (Assert.Single differences).Failure |> Option.defaultValue "no difference found")

/// The same 30 changes, once for all the tests that look at them. Every answer of the prover is run as compiled code.
let private audited =
    lazy
        (let options = { MutationTesting.defaults with Count = 20; Full = true }
         MutationTesting.run catalog.Value Generated.library None (sample ()) options (TestSurroundings.current ())
         |> Result.defaultWith failwith)

let private unaudited clock =
    let options = { MutationTesting.defaults with Count = 20; Audit = false; Clock = clock }
    MutationTesting.run catalog.Value Generated.library None (sample ()) options (TestSurroundings.current ())
    |> Result.defaultWith failwith

let private calm = lazy (unaudited MutationTesting.defaults.Clock)

let private outcomes (report: MutationTesting.Report) =
    report.Mutants |> List.map (fun mutant -> mutant.Line, mutant.Before, mutant.After, mutant.Outcome)

let private runs (report: MutationTesting.Report) =
    report.Mutants |> List.collect _.Audits |> List.filter (fun audit -> audit.Tier <> "difference")

[<Fact>]
let ``changes get the same outcome without a second run of the prover's answers`` () =
    Assert.Equal<(int * string * string * string) list>(outcomes audited.Value, outcomes calm.Value)
    Assert.Contains(outcomes calm.Value, fun (_, _, _, outcome) -> outcome = "KILLED")
    Assert.True(runs audited.Value |> List.sumBy _.Trials > 0)
    Assert.Equal(0, runs calm.Value |> List.sumBy _.Trials)

/// Every look at the clock costs 25 ms here. Quick proofs run out of time, as on a busy computer, and full ones do not.
[<Fact>]
let ``changes get the same outcome when the computer is too busy for quick proofs`` () =
    let time = ref 0L
    let busy = unaudited (fun () -> System.Threading.Interlocked.Add(time, 25L))
    Assert.Equal<(int * string * string * string) list>(outcomes calm.Value, outcomes busy)

[<Fact>]
let ``the time a change took is measured by the clock that is given`` () =
    let options = { MutationTesting.defaults with Count = 2; Audit = false; Clock = fun () -> 5L }
    let report =
        MutationTesting.run catalog.Value Generated.library None (sample ()) options (TestSurroundings.current ())
        |> Result.defaultWith failwith
    Assert.NotEmpty report.Mutants
    Assert.All(report.Mutants, (fun mutant -> Assert.Equal(0L, mutant.Milliseconds)))

[<Fact>]
let ``mutation options reject counts outside the work bound`` () =
    for count in [ 0; 2001 ] do
        let result =
            MutationTesting.run
                catalog.Value
                Generated.library
                None
                (sample ())
                { MutationTesting.defaults with Count = count }
                (TestSurroundings.current ())
        Assert.Equal(Error "Mutation count must be between 1 and 2000; reduce --count.", result)

[<Fact>]
let ``fixed mutations never receive a false proof`` () =
    let report = audited.Value
    Assert.Equal(20, report.Valid)
    Assert.False(MutationTesting.hasBugs report, MutationTesting.text report)
    let proved = runs report |> List.filter (fun audit -> audit.Verdict = "Proved")
    Assert.NotEmpty proved
    Assert.All(proved, fun audit -> Assert.True(audit.Trials > 0 && audit.Problem = "", sprintf "%A" audit))

[<Fact>]
let ``the mutate command reports every change with its place, before and after`` () =
    let start =
        System.Diagnostics.ProcessStartInfo("dotnet", RedirectStandardOutput = true, RedirectStandardError = true)
    if Path.GetFileNameWithoutExtension System.Environment.ProcessPath = "dotnet" then
        start.FileName <- System.Environment.ProcessPath
        start.ArgumentList.Add(Path.Combine(System.AppContext.BaseDirectory, "dotelm.dll"))
    else
        start.FileName <- Path.Combine(System.AppContext.BaseDirectory, "dotelm")
    for argument in
        [
            "mutate"
            "--project"
            Path.Combine(__SOURCE_DIRECTORY__, "fixtures/mutation/ticket")
            "--count"
            "8"
            "--format"
            "json"
        ] do
        start.ArgumentList.Add argument
    use command = System.Diagnostics.Process.Start start
    let output = command.StandardOutput.ReadToEnd()
    let problems = command.StandardError.ReadToEnd()
    command.WaitForExit()
    Assert.True((command.ExitCode = 0), problems + output)
    let report = System.Text.Json.JsonDocument.Parse(output).RootElement
    Assert.Equal(8, report.GetProperty("valid").GetInt32())
    for mutant in report.GetProperty("mutants").EnumerateArray() do
        Assert.EndsWith(".elm", mutant.GetProperty("File").GetString())
        Assert.True(mutant.GetProperty("Line").GetInt32() > 0)
        Assert.NotEqual<string>(mutant.GetProperty("Before").GetString(), mutant.GetProperty("After").GetString())

[<Fact>]
let ``multi-line conditions print so that they parse again and their changes are kept`` () =
    let text =
        """module Meter exposing (Meter, add)
type Meter = Meter Int
invariant (Meter n) ->
    case n of
        0 -> True
        _ -> n > 0
add : Int -> Meter -> Int
add count meter =
    ensures
        case meter of
            Meter before -> result >= before
    case meter of
        Meter before -> before + count"""
    let printed = Parser.parseModule text |> Result.map Printer.printModule
    Assert.True(printed |> Result.bind Parser.parseModule |> Result.isOk, sprintf "%A" printed)
    Assert.Contains(Mutations.generate text, fun change -> change.Source.Contains "result > before")

/// An input whose own rule faults (`-a.limit` at the smallest Int) does not meet its assumptions, so it is not a
/// counterexample to a proof: the compiled audit discards it, as the checker's replay does.
[<Fact>]
let ``compiled audit discards inputs whose own rules fault`` () =
    let modules =
        lower [
            source
                "Ledger"
                """module Ledger exposing (Account, open, same)
type Account = Account { balance : Int, limit : Int }
invariant (Account a) -> a.limit >= 0 || a.balance >= -a.limit
open : Account
open = Account { balance = 0, limit = 0 }
same : Account -> Account
same a = a"""
        ]
    let report =
        Checks
            .Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(modules, quick = false)
    let same = report.Answers |> List.find (fun answer -> answer.Property.Name = "same/Account.invariant1")
    Assert.Equal(Checks.Verdict.Proved, same.Verdict)
    let results =
        MutationReplay.audit
            Generated.library
            (Bootstrap.contents catalog.Value)
            modules
            report
            217
            "full"
            (TestSurroundings.current ())
    let audited = results |> List.find (fun result -> result.Property = "Ledger.same/Account.invariant1")
    Assert.True(audited.Failure.IsNone, defaultArg audited.Failure "")
    Assert.True(audited.Trials > 0)
