module DotElm.Tests.TestAdapterTests

open System
open DotElm
open DotElm.Cli
open DotElm.Compiler
open DotElm.Compiler.Checking
open Xunit

let private realCatalog () =
    match Catalogs.loadWithTests Libraries.root |> DotElm.Cli.Host.run with
    | Ok catalog -> catalog
    | Error problems -> failwith (Diagnostics.text problems)

[<Fact>]
let ``verification loads the real bundled runner without an option`` () =
    let source =
        """module Compatibility exposing (suite)
import Expect
import Test exposing (describe, test)
import Test.Runner
import Random
suite = describe "real package" [ test "equal" (\_ -> Expect.equal 1 1) ]
runners = Test.Runner.fromTest 1 (Random.initialSeed 0) suite
"""
    let reply = Libraries.checkAll (realCatalog ()) [ source ]
    Assert.True(reply.Diagnostics.IsEmpty, Diagnostics.text reply.Diagnostics)
    Assert.True(Libraries.published "Test.Runner" reply)

[<Theory>]
[<InlineData("Test.Html.Event")>]
[<InlineData("Test.Html.Query")>]
[<InlineData("Test.Html.Selector")>]
let ``unbundled html dependencies are explicit`` name =
    let reply = Libraries.checkAll (realCatalog ()) [ $"module M exposing (value)\nimport {name}\nvalue = ()" ]
    let diagnostic = reply.Diagnostics |> List.find (fun item -> item.Path = "M.elm")
    Assert.Equal("R001", diagnostic.Code)
    Assert.Equal($"module '{name}' requires elm/html and elm/virtual-dom, which are not bundled", diagnostic.Found)

[<Fact>]
let ``ordinary catalogs never parse or check test package modules`` () =
    let catalog = Libraries.catalog.Value
    Assert.DoesNotContain(Bootstrap.trees catalog, fun (source, _) -> source.Id.Package = "elm-explorations/test@1.2.1")
    Assert.False((Libraries.files ()).ContainsKey "vendor/elm-explorations-test/src/Test.elm")

[<Fact>]
let ``the fuzz adapter has verified IL and direct calls rather than reflective test discovery`` () =
    let source =
        Libraries.moduleOf
            """module Spec exposing (suite)
import Expect
import Fuzz
import Test exposing (fuzz)
suite = fuzz (Fuzz.intRange 10 50) "broken" (\value -> Expect.equal 0 value)
"""
    let source = { source with Path = "tests/Spec.elm" }
    let prepared =
        TestAdapter.prepare (realCatalog ()) [ typeof<DotElm.Core.Order>.Assembly ] [ source ]
        |> Result.defaultWith (Diagnostics.text >> failwith)
    let image = TestAdapter.image prepared prepared.Roots.Head |> Result.defaultWith (String.concat "\n" >> failwith)
    let problems = Generated.verify image
    Assert.True(problems.IsEmpty, String.concat "\n" problems)

/// `code` is tested by one test that is there from the start.
let private counted code =
    let file path text = { Libraries.moduleOf text with Path = path }
    [
        file "src/Count.elm" ("module Count exposing (..)\n" + code)
        file
            "tests/Spec.elm"
            """module Spec exposing (suite)
import Count
import Expect
import Test exposing (test)
suite = test "counts" (\_ -> Expect.equal 3 (Count.up 3))
"""
    ]

let private assemblies = [ typeof<DotElm.Core.Order>.Assembly ]

[<Fact>]
let ``an adapter that knows the project from before makes the same programs as a new one`` () =
    let catalog = realCatalog ()
    let known = TestAdapter.Adapter(catalog, assemblies)
    let images (prepared: Result<TestAdapter.Prepared, Diagnostic list>) =
        prepared
        |> Result.mapError (List.map _.Code)
        |> Result.map (fun prepared -> [
            for root in prepared.Roots do
                root.Id, TestAdapter.image prepared root |> Result.map Convert.ToHexString
        ])
    let first = counted "up n = n"
    let same (prepare: SourceFile list -> Result<TestAdapter.Prepared, Diagnostic list>) sources =
        Assert.Equal(images (TestAdapter.prepare catalog assemblies sources), images (prepare sources))
    same known.Prepare first
    // What is only tried leaves nothing behind.
    same known.Try (counted "up n = n + 1")
    same known.Try (counted "up n = n +")
    same known.Try first
    same known.Prepare (counted "up n = missing")
    same known.Prepare (counted "step = 1\nup n = n + step")
    same known.Prepare first

/// Two modules, each with tests of its own.
let private two first second = [
    let file path text = { Libraries.moduleOf text with Path = path }
    let suite name use' = $"module {name} exposing (suite)\nimport Expect\nimport Test exposing (Test, test)\n{use'}\n"
    file "src/First.elm" $"module First exposing (up)\nup : Int -> Int\n{first}\n"
    file "src/Second.elm" $"module Second exposing (down)\ndown : Int -> Int\n{second}\n"
    let first = suite "FirstSpec" "import First\nsuite : Test\nsuite = test \"up\" (\\_ -> Expect.equal 2 (First.up 1))"
    let second =
        suite "SecondSpec" "import Second\nsuite : Test\nsuite = test \"down\" (\\_ -> Expect.equal 0 (Second.down 1))"
    file "tests/FirstSpec.elm" first
    file "tests/SecondSpec.elm" second
]

[<Fact>]
let ``a test runs again only when something that it uses has changed, and when it did not pass`` () =
    let folder = IO.Directory.CreateTempSubdirectory "dotelm-reused-"
    let adapter = TestAdapter.Adapter(realCatalog (), assemblies)
    let run sources =
        for item: SourceFile in sources do
            let path = IO.Path.Combine(folder.FullName, item.Path)
            IO.Directory.CreateDirectory(IO.Path.GetDirectoryName path) |> ignore
            IO.File.WriteAllText(path, item.Text)
        let report = TestSuite.runWith adapter folder.FullName (TestSurroundings.current ()) None Verification.defaults
        report.Work.Reused, [ for item in report.Results -> item.Diagnostic.Id, item.Diagnostic.Code ]
    let passed = [ "FirstSpec.suite/up", "V001"; "SecondSpec.suite/down", "V001" ]
    let wrong = [ "FirstSpec.suite/up", "V001"; "SecondSpec.suite/down", "V002" ]
    try
        Assert.Equal((Some 0, passed), run (two "up n = n + 1" "down n = n - 1"))
        Assert.Equal((Some 2, passed), run (two "up n = n + 1" "down n = n - 1"))
        Assert.Equal((Some 1, wrong), run (two "up n = n + 1" "down n = n - 2"))
        // One that did not pass is never taken from before.
        Assert.Equal((Some 1, wrong), run (two "up n = n + 1" "down n = n - 2"))
        Assert.Equal((Some 1, passed), run (two "up n = 1 + n" "down n = n - 1"))
    finally
        folder.Delete true

[<Fact>]
let ``a change that makes an endless loop is caught`` () =
    let adapter = TestAdapter.Adapter(realCatalog (), assemblies)
    let folder = IO.Directory.CreateTempSubdirectory "dotelm-endless-"
    try
        let tests =
            TestSuite.forMutation folder.FullName adapter (counted "up n = n") (TestSurroundings.current ())
            |> Option.get
        Assert.Empty tests.Baseline
        Assert.Equal(None, tests.Failing(counted "up n = n + 0"))
        Assert.Equal(Some "Spec.suite/counts", tests.Failing(counted "up n = up n"))
    finally
        folder.Delete true

/// A busy computer takes longer over every test, so the limit is not about seconds alone.
[<Theory>]
[<InlineData(0L, 1000)>]
[<InlineData(100L, 1000)>]
[<InlineData(300L, 3000)>]
[<InlineData(900L, 5000)>]
let ``a changed program gets ten times as long as the slowest test took, within bounds`` (slowest: int64, limit: int) =
    Assert.Equal(limit, TestSuite.limitAfter slowest)

[<Fact>]
let ``runThunk returns only Elm faults and preserves their message`` () =
    let fault = ElmFault("F006", "tests/M.elm M.value", 0L, "finished code", "todo", "Write it.")
    let thunk =
        { new Fn<Unit, int>() with
            member _.Call _ = raise fault
        }
    match DotElm.Core.Testing.RunThunk thunk with
    | :? DotElm.Core.Result<string, int>.Err as error -> Assert.Equal(fault.Message, error.Item0)
    | _ -> failwith "an ElmFault must become Err"
    let crash =
        { new Fn<Unit, int>() with
            member _.Call _ = raise (InvalidOperationException "crash")
        }
    Assert.Throws<InvalidOperationException>(fun () -> DotElm.Core.Testing.RunThunk crash |> ignore) |> ignore
