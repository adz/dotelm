/// After an edit only the rules that it can matter to are proved again. The answers are those of a new compiler.
module DotElm.Tests.ProvingAgainTests

open System
open System.IO
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Edits
open DotElm.Tests.Libraries
open Xunit

/// What a new compiler says of these sources.
let private anew known (sources: SourceFile list) =
    let folder = Directory.CreateTempSubdirectory "dotelm-anew-"
    try
        write folder.FullName sources
        Proving.prove known (TestSurroundings.current ()) folder.FullName own sources |> Host.run
    finally
        folder.Delete true

let private compare (folder: string) seed edits =
    let start = sourcesOf folder
    let random = Random(seed: int)
    let known, knownBefore = Proving.Known([], everySample = true), Proving.Known([], everySample = true)
    use staying = Proving.staying nowhere.Value known
    let again sources =
        Proving.proveAgain staying known None (TestSurroundings.current ()) nowhere.Value own sources |> Host.run
    /// A line for each answer or error.
    let lines found =
        match found with
        | Ok(Ok(report: Checks.Report)) -> report.Answers |> List.map (fun answer -> answer.ToString())
        | Ok(Error errors) -> errors |> List.map (fun (error: Diagnostic) -> error.ToString())
        | Error reason -> failwith reason
    let mutable now, right, proved = start, start, 0
    for number in 1..edits do
        if number > 1 then
            // An edit to a program that is wrong already mostly shows the same mistake.
            let from = if random.Next 4 = 0 then start else right
            let place = random.Next from.Length
            now <-
                from
                |> List.mapi (fun index source ->
                    if index = place then { source with Text = edited random number source.Text } else source)
        let found = anew knownBefore now
        match found with
        | Ok(Ok _) ->
            right <- now
            proved <- proved + 1
        | _ -> ()
        let expected, actual = lines found, lines (again now)
        if expected <> actual then
            let only one other = List.except other one |> List.truncate 2 |> String.concat "\n"
            let place = Directory.CreateTempSubdirectory "dotelm-differs-"
            write place.FullName now
            let differs = $"A new one:\n{only expected actual}\nThis one:\n{only actual expected}"
            failwith $"Edit {number} of seed {seed}, in {place.FullName}. {differs}"
    Assert.True((proved * 4 > edits * 3), $"Only {proved} of {edits} in {folder} were programs without a mistake.")
    // Each was answered by the one that stays.
    Assert.Equal((1, edits), staying.Work)

/// `apart` has its rules in other modules than its code, so an edit there doesn't touch the module of a rule.
[<Fact>]
let ``after any edits every rule gets the answer of a new compiler`` () =
    [|
        "tests/DotElm.Tests/fixtures/apart", 2
        "tests/DotElm.Tests/fixtures/apart", 4
        "tests/DotElm.Tests/fixtures/mutation/meter3", 1
        "examples/contracts", 3
    |]
    |> Array.Parallel.iter (fun (folder, seed) -> compare folder seed 25)

[<Fact>]
let ``an answer that names a line of another module follows it`` () =
    let start = sourcesOf "tests/DotElm.Tests/fixtures/apart"
    let known = Proving.Known []
    use staying = Proving.staying nowhere.Value known
    let calling sources =
        let report =
            Proving.proveAgain staying known None (TestSurroundings.current ()) nowhere.Value own sources
            |> Host.run
            |> Result.defaultWith failwith
            |> Result.defaultWith (Diagnostics.text >> failwith)
        report.Answers |> List.find (fun answer -> answer.Property.Name.StartsWith "percent/requires1")
    Assert.Contains("at src/Middle.elm:8", (calling start).Diagnostic.Found)
    let moved =
        start
        |> List.map (fun source ->
            if source.Path = "src/Middle.elm" then
                { source with Text = source.Text.Replace("import Low\n", "import Low\n\n") }
            else
                source)
    Assert.Contains("at src/Middle.elm:9", (calling moved).Diagnostic.Found)
    Assert.Equal((1, 2), staying.Work)

[<Fact>]
let ``every sample is tried when that is asked for, and otherwise as many as there is time for`` () =
    let slow (cases: int64 array array) : Result<RuleRuns.Batch, string> =
        Threading.Thread.Sleep 5
        Ok { Ran = cases.Length; Met = cases.Length; Failure = None }
    let cases = Array.init 64 (fun number -> [| int64 number |])
    Assert.Equal("1 1", Proving.batchOf (Some 0L) slow cases)
    Assert.Equal("64 64", Proving.batchOf None slow cases)

[<Fact>]
let ``work that asks nothing ends when it may not go on`` () =
    let mutable asked = 0
    let go () =
        asked <- asked + 1
        asked < 3
    let work = Axial.Flow.sleep (TimeSpan.FromMinutes 10.) |> Axial.Flow.map (fun () -> "done")
    Assert.Equal(Error "It was stopped.", Proving.whileAllowed go work |> Host.run)
    Assert.Equal(3, asked)
    Assert.Equal(Ok "done", Proving.whileAllowed (fun () -> true) (Axial.Flow.succeed "done") |> Host.run)
