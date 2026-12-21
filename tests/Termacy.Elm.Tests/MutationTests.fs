module Termacy.Elm.Tests.MutationTests

open System.IO
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Tests.GenerateTests
open Xunit

let private sample () =
    let folder = Path.Combine(__SOURCE_DIRECTORY__, "fixtures/mutation/sample")
    Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories)
    |> Array.sort
    |> Array.map (fun path -> { Libraries.moduleOf (File.ReadAllText path) with Path = Path.GetRelativePath(folder, path) })
    |> List.ofArray

let private run count full sources =
    MutationTesting.run catalog.Value Generated.library sources { MutationTesting.defaults with Count = count; Full = full }
    |> Result.defaultWith failwith

[<Fact>]
let ``syntax mutations include claims and every required mutation kind`` () =
    let changes = sample () |> List.collect (fun file -> Mutations.generate file.Text)
    for kind in [ "comparison"; "literal-bound"; "boolean-swap"; "drop-conjunct"; "add-conjunct"; "arithmetic-swap"; "arithmetic-bound"; "branch-swap"; "argument-swap"; "case-result"; "remove-guard"; "record-field"; "remove-error-check" ] do
        Assert.True(changes |> List.exists (fun change -> change.Kind = kind), "Missing mutation kind: " + kind)
    Assert.Contains(changes, fun change -> change.Source.Contains("ensures (result > 0)"))
    Assert.Contains(changes, fun change -> change.Source.Contains("requires (count > 0)"))
    Assert.Contains(changes, fun change -> change.Source.Contains("invariant (Counter count) -> (count > 0)"))
    let inputs = changes |> List.mapi (fun index change -> index, change)
    let select () = Mutations.spread (fun _ -> "sample") 42 50 inputs |> List.map (fun (index, change) -> index, change.Source)
    Assert.Equal<(int * string) list>(select (), select ())

[<Fact>]
let ``recursive argument encodings share their constructor choice`` () =
    let modules = lower [ { source "Encoding" "module Encoding exposing (..)\ntype Tree = Empty | Node Tree Int Tree\nlaw : Tree -> Tree -> Bool\nlaw first second = first == second" with Path = "checks/Encoding.elm" } ]
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun definition -> definition.Name, definition) |> Map.ofSeq
    let kind = Type.Named({ Module = appModule "Encoding"; Name = "Tree" }, [])
    let plan = ChecksInput.makeSampled types [ kind; kind ] 3 |> Result.defaultWith failwith
    let example = "(Node Empty 0 Empty) (Node Empty (-1) (Node Empty 0 Empty))"
    let words = MutationReplay.counterexampleWords plan example |> Option.defaultWith (fun () -> failwith "counterexample was not encoded")
    Assert.Equal(example, ChecksInput.show plan words)

[<Fact>]
let ``compiled audit detects a planted false proof and a false counterexample`` () =
    let modules = lower [ { source "Oracle" "module Oracle exposing (..)\nfalseLaw : Int -> Bool\nfalseLaw number = number > 0\ntrueLaw : Int -> Bool\ntrueLaw number = number == number" with Path = "checks/Oracle.elm" } ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    let answers =
        report.Answers |> List.map (fun answer ->
            if answer.Property.Name = "falseLaw" then { answer with Verdict = Checks.Verdict.Proved }
            else { answer with Verdict = Checks.Verdict.Refuted; Counterexample = Some "0" })
    let results = MutationReplay.audit Generated.library (Bootstrap.contents catalog.Value) modules { report with Answers = answers } 217 "full"
    Assert.Contains(results, fun result -> result.Property = "Oracle.falseLaw" && result.Failure.IsSome)
    Assert.Contains(results, fun result -> result.Property = "Oracle.trueLaw" && result.Reproduced = Some false)

[<Fact>]
let ``changed results that satisfy weak conditions are missed rather than equivalent`` () =
    let report = run 20 true [ source "Weak" "module Weak exposing (value)\nvalue : Int\nvalue =\n    ensures result >= 0\n    1" ]
    let missed = report.Mutants |> List.filter (fun mutant -> mutant.Outcome = "MISSED")
    Assert.NotEmpty missed
    Assert.All(missed, fun mutant -> Assert.Contains(mutant.Audits, fun audit -> audit.Tier = "difference" && audit.Failure.IsSome))
    Assert.Contains("conditions too weak", MutationTesting.text report)

[<Fact>]
let ``a difference outside requires is not a missed condition`` () =
    let original = lower [ source "Guarded" "module Guarded exposing (value)\nvalue : Int -> Int\nvalue number =\n    requires number >= 0\n    ensures result == number\n    number" ]
    let changed = lower [ source "Guarded" "module Guarded exposing (value)\nvalue : Int -> Int\nvalue number =\n    requires number >= 0\n    ensures result == number\n    if number < 0 then 0 else number" ]
    let answer = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run(original).Answers.Head
    let differences = MutationValues.compare Generated.library (Bootstrap.contents catalog.Value) (Set.singleton (appModule "Guarded")) original changed answer 217
    Assert.NotEmpty differences
    Assert.All(differences, fun audit -> Assert.True(audit.Failure.IsNone, sprintf "%A" audit))

[<Fact>]
let ``mutation options reject counts outside the work bound`` () =
    for count in [ 0; 2001 ] do
        let result = MutationTesting.run catalog.Value Generated.library (sample ()) { MutationTesting.defaults with Count = count }
        Assert.Equal(Error "Mutation count must be between 1 and 2000; reduce --count.", result)

[<Fact>]
let ``fifty fixed mutations never receive a false proof`` () =
    let report = run 50 true (sample ())
    Assert.Equal(50, report.Valid)
    Assert.False(MutationTesting.hasBugs report, MutationTesting.text report)
    let proved = report.Mutants |> List.collect _.Audits |> List.filter (fun audit -> audit.Verdict = "Proved" && audit.Tier <> "difference")
    Assert.NotEmpty proved
    Assert.All(proved, fun audit -> Assert.True(audit.Trials > 0 && audit.Problem = "", sprintf "%A" audit))
