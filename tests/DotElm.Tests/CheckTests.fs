/// `dotelm check` gives one answer about types, rules and tests.
module DotElm.Tests.CheckTests

open System
open System.IO
open System.Collections.Concurrent
open System.Threading
open Axial
open DotElm.Cli
open DotElm.Compiler.Checking
open Xunit

let private stock condition =
    $"""module Stock exposing (take)


take : Int -> Int -> ( Int, Int )
take wanted onShelf =
    requires wanted >= 0 && onShelf >= 0
    ensures Tuple.first result + Tuple.second result == onShelf
{condition}    if wanted >= onShelf then
        ( onShelf, 0 )

    else
        ( wanted, onShelf - wanted )
"""

let private spec expected =
    $"""module Spec exposing (suite)

import Expect
import Stock
import Test exposing (Test)


suite : Test
suite =
    Test.test "takes what is there" (\_ -> Expect.equal ( {expected}, 0 ) (Stock.take 5 3))
"""

let private inProject files (work: string -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-check-"
    try
        for path, (text: string) in files do
            let path = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        work folder.FullName
    finally
        folder.Delete true

let private checks files expectedCode (expected: string list) =
    inProject files (fun folder ->
        let code, output, errors = VerificationTests.invoke [ "check"; "--project"; folder ]
        Assert.True((code = expectedCode), $"{code}: {output}{errors}")
        for part in expected do
            Assert.Contains(part, output))

let private strong = "    ensures Tuple.second result >= 0\n"

[<Fact>]
let ``rules and tests are answered together`` () =
    checks [ "src/Stock.elm", stock strong; "tests/Spec.elm", spec "3" ] 0 [ "OK: 3 rules proved, 1 test passed." ]

[<Fact>]
let ``a failing test and a failing rule are both told at once`` () =
    let wrong = (stock strong).Replace("onShelf - wanted )", "onShelf - wanted + 1 )")
    checks [ "src/Stock.elm", wrong; "tests/Spec.elm", spec "4" ] 1 [
        "NOT OK: 3 problems"
        "Stock.elm:7:5: this rule is broken"
        "test failed: Spec.suite/takes what is there"
    ]

[<Fact>]
let ``an error in the code is told alone`` () =
    checks [ "src/Stock.elm", (stock strong).Replace("( onShelf, 0 )", "onShelf"); "tests/Spec.elm", spec "3" ] 1 [
        "src/Stock.elm:"
        ": error "
        "NOT OK: 1 problem."
    ]

[<Fact>]
let ``a rule that says too little is pointed out and fails nothing`` () =
    checks [ "src/Stock.elm", stock "" ] 0 [ "OK: 1 rule proved."; "src/Stock.elm:8:8: no rule or test notices if" ]

[<Fact>]
let ``without rules or tests it says so`` () =
    checks [ "src/Main.elm", "module Main exposing (one)\n\n\none : Int\none =\n    1\n" ] 0 [
        "No rule or test says what the program must do."
    ]

[<Fact>]
let ``saving a file gives a new answer`` () =
    inProject [ "src/Stock.elm", stock strong ] (fun folder ->
        let catalog =
            Catalogs.load Project.libraries
            |> Host.run
            |> Result.bind Project.withTests
            |> Result.defaultWith (fun _ -> failwith "catalog")
        let checker =
            Everything.Checker(folder, catalog, [ typeof<DotElm.Core.Order>.Assembly ], TestSurroundings.current ())
        use stop = new CancellationTokenSource(TimeSpan.FromMinutes 1.)
        use said = new BlockingCollection<string>()
        let watching =
            Tasks.Task.Run(fun () ->
                Everything.watch checker ((Project.checksReader folder).Poll said.Add) said.Add
                |> _.RunSynchronously(Host.live, stop.Token)
                |> ignore)
        let rec next (start: string) =
            let text = said.Take stop.Token
            if text.Contains start then () else next start
        let save (text: string) = File.WriteAllText(Path.Combine(folder, "src", "Stock.elm"), text)
        next "OK: 2 rules proved."
        save ((stock strong).Replace("onShelf - wanted )", "onShelf - wanted + 1 )"))
        next "NOT OK: "
        save (stock strong)
        next "OK: 2 rules proved."
        stop.Cancel()
        watching.Wait(TimeSpan.FromSeconds 20.) |> Assert.True)

[<Fact>]
let ``a file is read again when it changed, or could have without its time or size showing it`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm reader").FullName
    try
        let path = Path.Combine(folder, "src", "Main.elm")
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        let write (text: string) (time: DateTime) =
            File.WriteAllText(path, text)
            File.SetLastWriteTimeUtc(path, time)
        let reader = Project.sourcesReader folder
        let read () = reader.Read() |> Flow.map (List.map _.Text) |> Host.run |> Result.defaultWith (string >> failwith)
        let now, before = DateTime.UtcNow.AddMinutes 1., DateTime.UtcNow.AddMinutes -1.
        write "one" now
        Assert.Equal<string list>([ "one" ], read ())
        write "two" now
        Assert.Equal<string list>([ "two" ], read ())
        write "six" before
        Assert.Equal<string list>([ "six" ], read ())
        // The same time and size long after: this file is known, and is not opened.
        write "ten" before
        Assert.Equal<string list>([ "six" ], read ())
        write "seven" before
        Assert.Equal<string list>([ "seven" ], read ())
        File.Delete path
        Assert.Empty(read ())
    finally
        Directory.Delete(folder, true)

[<Fact>]
let ``a project can take a repeated import as a warning`` () =
    let files settings = [
        "src/A.elm", "module A exposing (T)\n\n\ntype T\n    = T Int\n"
        "src/B.elm", "module B exposing (T)\n\n\ntype T\n    = T Bool\n"
        "src/Use.elm",
        "module Use exposing (same)\n\nimport A exposing (T)\nimport B exposing (T)\n\n\n"
        + "same : T -> T\nsame t =\n    t\n"
        yield! settings
    ]
    let said settings expectedCode (expected: string) =
        inProject (files settings) (fun folder ->
            for arguments in [ []; [ "--fresh" ] ] do
                let code, output, errors = VerificationTests.invoke ([ "check"; "--project"; folder ] @ arguments)
                Assert.True((code = expectedCode), $"{code}: {output}{errors}")
                Assert.Contains(expected, output + errors))
    said [] 1 "'T' from A and from B"
    said [ "dotelm.json", "{ \"repeatedImports\": \"error\" }" ] 1 "'T' from A and from B"
    said
        [ "dotelm.json", "{ \"repeatedImports\": \"warn\" }" ]
        0
        "src/Use.elm:4:20: warning: 'T' is imported from A and from B. The last one counts."
