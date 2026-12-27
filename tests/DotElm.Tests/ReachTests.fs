/// A test need not run again while everything that it can get to stays the same. The fingerprint of that has to change
/// with any of it, and with nothing else.
module DotElm.Tests.ReachTests

open System
open System.IO
open DotElm.Assembling
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open Xunit

let private none: Native.Own = { RepeatedImports = RepeatedImports.Refused; Folders = []; Code = []; Listed = None }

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
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    let folder = Directory.CreateTempSubdirectory "dotelm-reach"
    try
        for path, text in [ "src/Shop/Price.elm", price; "tests/Shop/PriceTests.elm", tests ] do
            let path = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        work folder.FullName
    finally
        folder.Delete true

/// The fingerprints of `prices` and `counts` in a project with these two modules.
let private reached price tests =
    inProject price tests (fun folder ->
        let sources = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith)
        let text =
            Assembled.tests id "Tests" folder none false sources
            |> Option.defaultWith (fun () -> failwith "refused")
            |> fun (_, text, _) -> text
        let reach = Reach text
        let from name = reach.From("Shop.PriceTests", name)
        Assert.True((from "prices").HasValue && (from "counts").HasValue)
        (from "prices").Value, (from "counts").Value)

let private before = lazy (reached price tests)

/// What stays the same after an edit of the module that is tested: `prices` and `counts`.
let private afterEdit (old: string) (changed: string) =
    Assert.Contains(old, price)
    let prices, counts = reached (price.Replace(old, changed)) tests
    prices = fst before.Value, counts = snd before.Value

[<Fact>]
let ``only the tests that reach a change get another fingerprint`` () =
    Assert.Equal((false, true), afterEdit "300" "301")
    Assert.Equal((true, false), afterEdit "count + 1" "count + 2")

[<Fact>]
let ``a change behind a function that is passed on counts`` () =
    Assert.Equal((false, true), afterEdit "((+) price)" "((*) price)")

/// What each test gives, in words. `passed` holds the tests that need not run again.
let private outcomes passed folder =
    TestSuite.alone none assemblies folder false passed (TestSurroundings.current ())
    |> Option.map (fun (report, _) ->
        [ for item in report.Results -> item.Diagnostic.Id, item.Diagnostic.Code ], report.Work.Reused)

[<Fact>]
let ``leaving out what a change can't reach never changes the answer`` () =
    inProject price tests (fun folder ->
        let passed = TestSuite.nothingPassed ()
        outcomes passed folder |> ignore
        let mutable compared, reused = 0, 0
        for change in Mutations.generate price do
            File.WriteAllText(Path.Combine(folder, "src", "Shop", "Price.elm"), change.Source)
            match outcomes (TestSuite.nothingPassed ()) folder, outcomes passed folder with
            | Some(all, _), Some(some, left) ->
                Assert.Equal<(string * string) list>(all, some)
                compared <- compared + 1
                reused <- reused + Option.defaultValue 0 left
            | None, None -> ()
            | other -> failwith $"{other}"
        // Otherwise this would say nothing.
        Assert.True(compared > 8 && reused > 4, $"{compared} programs, {reused} tests left out"))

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
