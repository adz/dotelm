/// After an edit only the rules that it can matter to are proved again, and only such tests run. The answers are those
/// of a new compiler.
module DotElm.Tests.ProvingAgainTests

open System
open System.IO
open System.Text.RegularExpressions
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit

let private sourcesOf (folder: string) =
    let folder = Path.Combine(__SOURCE_DIRECTORY__, "..", "..", folder)
    (Project.checksReader folder).Read() |> Host.run |> Result.defaultWith (string >> failwith)

/// One of the places where this pattern is found becomes something else.
let private replaced (random: Random) (pattern: string) (change: string -> string) (text: string) =
    let found = Regex.Matches(text, pattern)
    if found.Count = 0 then
        text
    else
        let place = found[random.Next found.Count]
        text.Substring(0, place.Index) + change place.Value + text.Substring(place.Index + place.Length)

/// What people do to a file: other numbers, operators and names, new functions and rules, comments and empty lines.
let private edited (random: Random) number (text: string) =
    match random.Next 8 with
    | 0 -> text |> replaced random @"\b\d+\b" (fun _ -> string (random.Next 12))
    | 1 -> text |> replaced random " (<|>|<=|>=) " (fun _ -> [| " < "; " > "; " <= "; " >= " |][random.Next 4])
    | 2 -> text |> replaced random @" [-+] " (fun found -> if found = " + " then " - " else " + ")
    | 3 -> text |> replaced random @" (&&|\|\|) " (fun found -> if found = " && " then " || " else " && ")
    | 4 -> text + $"\n\nadded{number} : Int -> Int\nadded{number} given =\n    given\n"
    | 5 ->
        let body = $"given == {random.Next 3} || given /= 1"
        text + $"\n\nholds{number} : Int -> Bool\nholds{number} given =\n    {body}\n"
    | 6 -> text |> replaced random @"\n\n\n" (fun _ -> "\n\n\n-- A note.\n\n\n")
    | _ -> text |> replaced random @"\b(True|False)\b" (fun found -> if found = "True" then "False" else "True")

let private write folder (sources: SourceFile list) =
    for source in sources do
        let path = Path.Combine(folder, source.Path)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, source.Text)

/// What a new compiler says of these sources.
let private anew known (sources: SourceFile list) =
    let folder = Directory.CreateTempSubdirectory "dotelm-anew-"
    try
        write folder.FullName sources
        Proving.prove known false (TestSurroundings.current ()) folder.FullName own sources |> Host.run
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

/// The code of `apart` with tests of it, of which one fails from the start.
let private withTests () =
    let code = sourcesOf "tests/DotElm.Tests/fixtures/apart"
    let tests = sourcesOf "tests/DotElm.Tests/fixtures/tested"
    code @ tests |> List.sortBy (fun (source: SourceFile) -> source.Path)

let private assemblies = typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode

let private checker folder isAskedAgain =
    new Everything.Checker(folder, own, assemblies, TestSurroundings.current (), isAskedAgain = isAskedAgain)

let private said (answer: Everything.Answer) = [
    for item in answer.Report.Results ->
        $"{item.Diagnostic} {item.Basis} {item.Seed} {item.Arguments} {item.Shrink} {item.Diff}"
]

/// Gives a checker that stays for the project with tests, which has seen its start, and what a new one says of these
/// sources. That one reads them from the folder.
let private withStaying start work =
    let folder = (Directory.CreateTempSubdirectory "dotelm-tested-").FullName
    File.Copy(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/tested/elm.json"), Path.Combine(folder, "elm.json"))
    write folder start
    use staying = checker folder true
    staying.Check start |> ignore
    let anew sources =
        write folder sources
        use anew = checker folder false
        anew.Check sources
    work staying anew
    Directory.Delete(folder, true)

let private same (number: string) (expected: Everything.Answer) (actual: Everything.Answer) =
    let expected, actual = said expected, said actual
    if expected <> actual then
        let only one other = List.except other one |> List.truncate 2 |> String.concat "\n"
        failwith $"Edit {number}. A new one:\n{only expected actual}\nThis one:\n{only actual expected}"

let private compareTests seed =
    let start = withTests ()
    let random = Random(seed: int)
    withStaying start (fun staying anew ->
        let mutable right = start
        for number in 1..12 do
            let from = if random.Next 4 = 0 then start else right
            let place = random.Next from.Length
            let now =
                from
                |> List.mapi (fun index source ->
                    if index = place then { source with Text = edited random number source.Text } else source)
            let expected = anew now
            if not (expected.Report.Results |> List.exists Everything.isMistake) then right <- now
            same $"{number} of seed {seed}" expected (staying.Check now)
        // Otherwise every program was a whole one.
        Assert.True(
            staying.TestsAgain > 6,
            $"Only {staying.TestsAgain} of 12 had a program of their own, with seed {seed}."
        ))

/// These share nothing, so they run side by side.
[<Fact>]
let ``after any edits every test gives what it gives a new compiler`` () =
    [| 1; 2 |] |> Array.Parallel.iter compareTests

[<Fact>]
let ``a test that is singled out leaves out the others until it no longer is`` () =
    let start = withTests ()
    let edited path (old: string) (changed: string) sources =
        sources
        |> List.map (fun (source: SourceFile) ->
            if source.Path = path then
                Assert.Contains(old, source.Text)
                { source with Text = source.Text.Replace(old, changed) }
            else
                source)
    let focused = start |> edited "tests/TopTests.elm" "Test.test \"low\"" "Test.only <| Test.test \"low\""
    let further = focused |> edited "src/Low.elm" "1 + count rest" "2 + count rest"
    let without = start |> edited "src/Low.elm" "1 + count rest" "2 + count rest"
    withStaying start (fun staying anew ->
        for number, sources in List.indexed [ focused; further; without; start ] do
            same (string number) (anew sources) (staying.Check sources)
        Assert.Equal(4, staying.TestsAgain))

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
