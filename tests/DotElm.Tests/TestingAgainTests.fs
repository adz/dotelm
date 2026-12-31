/// After an edit only the tests that it can matter to run again. They give what they give a new compiler. Apart from
/// `ProvingAgainTests`, so that the two run side by side: they are the slowest there are.
module DotElm.Tests.TestingAgainTests

open System
open System.IO
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Edits
open DotElm.Tests.Libraries
open Xunit

/// The code of `apart` with tests of it, of which one fails from the start.
let private withTests () =
    let code = sourcesOf "tests/DotElm.Tests/fixtures/apart"
    let tests = sourcesOf "tests/DotElm.Tests/fixtures/tested"
    code @ tests |> List.sortBy (fun (source: SourceFile) -> source.Path)

let private assemblies = typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode

let private checker folder isAskedAgain =
    new Everything.Checker(
        folder,
        own,
        assemblies,
        TestSurroundings.current (),
        isAskedAgain = isAskedAgain,
        helpers = Proofs.helpers.Value
    )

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
