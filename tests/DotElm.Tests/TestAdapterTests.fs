module DotElm.Tests.TestAdapterTests

open System
open DotElm
open DotElm.Cli
open DotElm.Compiler
open DotElm.Compiler.Checking
open Xunit

let private realCatalog () =
    match Bootstrap.loadIncluding "verification-signatures" Libraries.root with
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
    let catalog = Bootstrap.load Libraries.root |> Result.defaultWith (Diagnostics.text >> failwith)
    Assert.DoesNotContain(Bootstrap.trees catalog, fun (source, _) -> source.Id.Package = "elm-explorations/test@1.2.1")
    Assert.False((Bootstrap.read Libraries.root).ContainsKey "vendor/elm-explorations-test/src/Test.elm")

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
