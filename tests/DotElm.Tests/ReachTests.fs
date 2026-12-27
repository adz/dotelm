/// A test need not run again while everything that it can get to stays the same. The fingerprint of that has to change
/// with any of it, and with nothing else.
module DotElm.Tests.ReachTests

open System
open System.IO
open DotElm.Assembling
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Tests.Libraries
open Xunit

let private assemblies = typeof<DotElm.Core.Order>.Assembly :: DotElm.Cli.Libraries.officialCode

let private price =
    """module Shop.Price exposing (Size(..), delivery, larger, total)


type Size
    = Small
    | Large


delivery : Size -> Int
delivery size =
    case size of
        Small ->
            300

        Large ->
            500


total : Int -> Size -> Int
total price size =
    List.map ((+) price) [ delivery size ] |> List.sum


larger : Int -> Int
larger count =
    count + 1
"""

let private tests =
    """module Shop.PriceTests exposing (counts, prices)

import Expect
import Shop.Price as Price
import Test exposing (Test, test)


prices : Test
prices =
    test "a small one" <| \_ -> Price.total 100 Price.Small |> Expect.equal 400


counts : Test
counts =
    test "one more" <| \_ -> Price.larger 1 |> Expect.equal 2
"""

let private inProject (price: string) (tests: string) (work: string -> 'answer) =
    quickCompiler.Force() |> ignore
    let folder = Directory.CreateTempSubdirectory "dotelm-reach"
    try
        for path, text in [ "src/Shop/Price.elm", price; "tests/Shop/PriceTests.elm", tests ] do
            let path = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        work folder.FullName
    finally
        folder.Delete true

let private sourcesIn folder = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith)

/// The fingerprints of `prices` and `counts` in a project with these two modules.
let private reached price tests =
    inProject price tests (fun folder ->
        let found =
            Assembled.tests id "Tests" folder own false (sourcesIn folder)
            |> Result.defaultWith (fun refusal -> failwith $"{refusal}")
        let reach = Reach found.Text
        let from name = reach.From("Shop.PriceTests", name)
        Assert.True((from "prices").HasValue && (from "counts").HasValue)
        (from "prices").Value, (from "counts").Value)

let private before = lazy (reached price tests)

let private edited (old: string) (changed: string) =
    Assert.Contains(old, price)
    price.Replace(old, changed)

/// What stays the same after an edit of the module that is tested: `prices` and `counts`.
let private afterEdit old changed =
    let prices, counts = reached (edited old changed) tests
    prices = fst before.Value, counts = snd before.Value

[<Fact>]
let ``only the tests that reach a change get another fingerprint`` () =
    Assert.Equal((false, true), afterEdit "300" "301")
    Assert.Equal((true, false), afterEdit "count + 1" "count + 2")

[<Fact>]
let ``a change behind a function that is passed on counts`` () =
    Assert.Equal((false, true), afterEdit "((+) price)" "((*) price)")

/// What each test gives, in words, and how many did not run. `passed` holds the tests that need not run again.
let private outcomes passed folder =
    let sources = sourcesIn folder
    let surroundings = TestSurroundings.current ()
    let report =
        match TestSuite.remembering own assemblies folder false passed surroundings sources with
        | Some(report, _) -> report
        | None -> failwith "The project has rules."
    [ for item in report.Results -> item.Diagnostic.Id, item.Diagnostic.Code ], Option.defaultValue 0 report.Work.Reused

[<Fact>]
let ``leaving out what a change can't reach never changes the answer`` () =
    let changes = [
        "300", "301"
        "300", "299 + 1"
        "500", "501"
        "Small ->",
        "Small ->\n            200\n\n        Large ->\n            500\n\n\nunused size =\n    case size of\n        Small ->"
        "((+) price)", "((*) price)"
        "((+) price)", "((-) price)"
        "List.sum", "List.product"
        "[ delivery size ]", "[ delivery size, 0 ]"
        "[ delivery size ]", "[ delivery Large ]"
        "count + 1", "count + 2"
        "count + 1", "1 + count"
        "count + 1", "count"
    ]
    inProject price tests (fun folder ->
        let passed = TestSuite.nothingPassed ()
        outcomes passed folder |> ignore
        let mutable reused = 0
        for old, changed in changes do
            File.WriteAllText(Path.Combine(folder, "src", "Shop", "Price.elm"), edited old changed)
            let all, _ = outcomes (TestSuite.nothingPassed ()) folder
            let some, left = outcomes passed folder
            Assert.Equal<(string * string) list>(all, some)
            reused <- reused + left
        // Otherwise this would say nothing.
        Assert.True(reused > 6, $"{reused} tests left out"))

[<Fact>]
let ``what is moved or added elsewhere changes nothing`` () =
    let added = "\n\nother : List Int -> List Int\nother items =\n    List.map (\\item -> item * 7) items\n\n\n"
    Assert.Equal((true, true), afterEdit "\n\ndelivery : " (added + "delivery : "))
    let more =
        tests
            .Replace("(counts, prices)", "(counts, more, prices)")
            .Replace(
                "prices : Test",
                "more : Test\nmore =\n    test \"seven\" <| \\_ -> Expect.equal 7 7\n\n\nprices : Test"
            )
    Assert.Equal(before.Value, reached price more)

[<Fact>]
let ``a value that does not exist has none`` () = Assert.False((Reach "").From("Shop.PriceTests", "prices").HasValue)
