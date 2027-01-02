/// `dotelm check` gives one answer about types, rules and tests.
module DotElm.Tests.CheckTests

open System
open System.IO
open System.Collections.Concurrent
open System.Threading
open Axial
open DotElm.Cli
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

/// The prover has no model of these library functions, which is no reason not to run them.
[<Fact>]
let ``a wrong rule about text, characters or numbers is found by running it`` () =
    let words =
        """module Words exposing (count, clean)


count : String -> Int
count text =
    List.length (String.words text)


clean : String -> String
clean =
    String.trim
"""
    let rules =
        """module Rules exposing (nothingHasNoWords, two, wrongConstant, wrongForSome, wrongOrder)

import Words


two : Bool
two =
    Words.count "a b" == 2


wrongConstant : Bool
wrongConstant =
    Words.count "a b" == 3


wrongForSome : String -> Bool
wrongForSome text =
    Words.clean text == text


wrongOrder : String -> Bool
wrongOrder text =
    text < "b"


nothingHasNoWords : Bool
nothingHasNoWords =
    String.all Char.isDigit "12" && round (sqrt 16) == 4 && not (String.any Char.isUpper "ab")
"""
    checks [ "src/Words.elm", words; "checks/Rules.elm", rules ] 1 [
        "NOT OK: 3 problems"
        "Rules.elm:13:5: this rule is broken"
        "Rules.elm:17:1: this rule is broken"
        "Rules.elm:22:1: this rule is broken"
    ]

let private shopStock =
    """module Stock exposing (Shop, add, count)

import Dict exposing (Dict)


type Shop =
    invariant Shop shop -> List.all (\count_ -> count_ >= 0) (Dict.values shop.stock)
    | Shop { stock : Dict String Int, prices : Dict String Float }


add : String -> Shop -> Shop
add name (Shop shop) =
    Shop { shop | stock = Dict.insert name 1 shop.stock }


count : String -> Shop -> Int
count name (Shop shop) =
    Dict.get name shop.stock |> Maybe.withDefault 0
"""

let private shopRules =
    """module Rules exposing (addingAddsOne, arrays, characters, fine, fractions, sets, sizes)

import Array exposing (Array)
import Dict exposing (Dict)
import Set exposing (Set)
import Stock exposing (Shop)


addingAddsOne : String -> Shop -> Bool
addingAddsOne name shop =
    Stock.count name (Stock.add name shop) == Stock.count name shop + 1


fine : String -> Shop -> Bool
fine name shop =
    Stock.count name shop >= 0


sizes : Dict Int Bool -> Bool
sizes dict =
    Dict.size dict < 2


sets : Set Char -> Bool
sets set =
    Set.isEmpty set


arrays : Array Int -> Bool
arrays array =
    Array.length array == 0


fractions : Float -> Bool
fractions number =
    toFloat (floor number) == number


characters : Char -> Bool
characters char =
    Char.isAlpha char
"""

/// The shop's stock is a dictionary, as in most programs.
[<Fact>]
let ``a rule about dictionaries, sets, arrays, fractions and characters is run`` () =
    checks [ "src/Stock.elm", shopStock; "checks/Rules.elm", shopRules ] 1 [
        "NOT OK: 6 problems"
        "Rules.elm:10:1: this rule is broken"
        "Rules.elm:20:1: this rule is broken"
        "(Dict.fromList ["
        "Rules.elm:25:1: this rule is broken"
        "Rules.elm:30:1: this rule is broken"
        "Rules.elm:35:1: this rule is broken"
        "Rules.elm:40:1: this rule is broken"
    ]

[<Fact>]
let ``a rule that could not run is not called tested`` () =
    let polymorphic = "module Rules exposing (same)\n\nsame : a -> Bool\nsame value =\n    value == value\n"
    checks [ "checks/Rules.elm", polymorphic ] 0 [ "this rule was not checked"; "1 rule NOT CHECKED" ]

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
let ``a change that only a mix of inputs shows is pointed out too`` () =
    let valve =
        """module Valve exposing (isOpen)


isOpen : Int -> Bool -> Bool
isOpen level isFull =
    ensures not (result && isFull)
    if level < 40 || level > 60 || isFull then
        False

    else
        True
"""
    checks [ "src/Valve.elm", valve ] 0 [
        "OK: "
        ": no rule or test notices if `40` becomes `41`."
        "`60` becomes `59`."
    ]

[<Fact>]
let ``without rules or tests it says so`` () =
    checks [ "src/Main.elm", "module Main exposing (one)\n\n\none : Int\none =\n    1\n" ] 0 [
        "No rule or test says what the program must do."
    ]

[<Fact>]
let ``saving a file gives a new answer`` () =
    inProject [ "src/Stock.elm", stock strong ] (fun folder ->
        let checker =
            new Everything.Checker(
                folder,
                DotElm.Tests.Libraries.own,
                [ typeof<DotElm.Core.Order>.Assembly ],
                TestSurroundings.current ()
            )
        use stop = new CancellationTokenSource(TimeSpan.FromMinutes 1.)
        use said = new BlockingCollection<string>()
        let watching =
            Tasks.Task.Run(fun () ->
                Everything.watch checker false ((Project.checksReader folder).Poll said.Add) said.Add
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

/// A checker of its own each time, as when the tool starts again, with a memory in the project's folder.
let private startAgain (folder: string) (key: byte) =
    let place: Remembered.Place = {
        Project = folder
        Path = Path.Combine(folder, "obj", "checked")
        Key = Array.create 32 key
    }
    let assemblies = [ typeof<DotElm.Core.Order>.Assembly ]
    let checker =
        let surroundings = TestSurroundings.current ()
        new Everything.Checker(folder, DotElm.Tests.Libraries.own, assemblies, surroundings, memory = place)
    let sources = (Project.checksReader folder).Read() |> Host.run |> Result.defaultWith (string >> failwith)
    let answer = checker.Check sources
    let gaps everywhere =
        checker.Gaps(sources, Everything.changes, everywhere, (fun () -> true)) |> Result.defaultWith failwith
    answer, gaps

[<Fact>]
let ``what was proved is still known when the tool starts again, for the same code and the same tool`` () =
    inProject [ "src/Stock.elm", stock strong ] (fun folder ->
        let write (text: string) = File.WriteAllText(Path.Combine(folder, "src", "Stock.elm"), text)
        let check key =
            let answer, _ = startAgain folder key
            answer.Kept, Everything.exitCode answer
        Assert.Equal((0, 0), check 1uy)
        let kept, code = check 1uy
        Assert.True((kept >= 2 && code = 0), $"{kept} kept, exit code {code}")
        // Another compiler begins from nothing, and leaves nothing for this one.
        Assert.Equal((0, 0), check 2uy)
        Assert.Equal((0, 0), check 1uy)
        // A mistake is found however much is known.
        write ((stock strong).Replace("onShelf - wanted )", "onShelf - wanted + 1 )"))
        Assert.Equal(1, snd (check 1uy))
        write (stock strong)
        // Half a file, as after a power failure, is no memory.
        let path = Path.Combine(folder, "obj", "checked")
        let bytes = File.ReadAllBytes path
        File.WriteAllBytes(path, bytes[.. bytes.Length / 2])
        Assert.Equal((0, 0), check 1uy))

[<Fact>]
let ``the last good answer is given again while nothing changed, and only then`` () =
    // Looking for missing rules in it takes no time, as there is hardly anything to change.
    let same = "module Same exposing (same)\n\n\nsame : Int -> Int\nsame n =\n    ensures result == n\n    n\n"
    let spec = spec >> _.Replace("Stock.take 5 3", "Same.same 3, 0").Replace("import Stock", "import Same")
    inProject [ "src/Same.elm", same; "tests/Spec.elm", spec "3" ] (fun folder ->
        let write (path: string) (text: string) =
            let path = Path.Combine(folder, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        // Checking writes what it found out, and giving an answer again doesn't.
        // The compiler in Elm and the one in F# have a file each.
        let found = [ for name in [ "checked"; "checked-quick" ] -> Path.Combine(folder, "obj", "dotelm", name) ]
        let check more =
            Directory.CreateDirectory(Path.GetDirectoryName found.Head) |> ignore
            List.iter File.Delete found
            let code, output, _ = VerificationTests.invoke ([ "check"; "--project"; folder ] @ more)
            code, output, List.exists File.Exists found
        let first = check []
        let code, output, _ = first
        Assert.Equal((0, true), (code, output.Contains "OK: 1 rule proved, 1 test passed."))
        Assert.Equal((code, output, false), check [])
        let isNew = check >> fun (_, _, worked) -> worked
        Assert.True(isNew [ "--all" ], "asked for everywhere")
        write "src/Same.elm" (same + "\n")
        Assert.True(isNew [], "another text")
        Assert.False(isNew [], "the same text")
        write
            "elm.json"
            ("""{ "type": "application", "source-directories": [ "src" ], "elm-version": "0.19.1", """
             + """"dependencies": { "direct": { "elm/core": "1.0.5" }, "indirect": {} }, """
             + """"test-dependencies": { "direct": { "elm-explorations/test": "1.2.1" }, "indirect": {} } }""")
        Assert.True(isNew [], "other settings")
        write "tests/Spec.elm" (spec "4")
        for _ in 1..2 do
            let code, output, worked = check []
            Assert.True((code = 1 && worked && output.Contains "test failed"), output)
        write "tests/Spec.elm" (spec "3")
        Assert.False(isNew [], "the code of the last good answer again")
        write "tests/recordings/Main/empty/none.txt" ""
        Assert.True(isNew [], "recordings are always tried"))

[<Fact>]
let ``changes are tried only where something is new or was missing, unless everywhere is asked for`` () =
    let same = "module Same exposing (same)\n\n\nsame : Int -> Int\nsame n =\n    n + 0\n"
    let law = "module Laws exposing (keeps)\n\nimport Same\n\n\nkeeps : Int -> Bool\nkeeps n =\n    Same.same n == n\n"
    inProject [ "src/Stock.elm", stock ""; "src/Same.elm", same; "checks/Laws.elm", law ] (fun folder ->
        let search everywhere =
            let _, gaps = startAgain folder 1uy
            gaps everywhere |> List.map (fun (gap: Everything.Gap) -> gap.Path) |> List.distinct |> List.sort
        Assert.Equal<string list>([ "src/Stock.elm" ], search false)
        // Still missing there, so it is said again.
        Assert.Equal<string list>([ "src/Stock.elm" ], search false)
        // Without the law nothing says what `same` gives, but its own text is not new.
        File.WriteAllText(Path.Combine(folder, "checks", "Laws.elm"), law.Replace("Same.same n == n", "n == n"))
        Assert.DoesNotContain("src/Same.elm", search false)
        Assert.Contains("src/Same.elm", search true)
        File.WriteAllText(Path.Combine(folder, "src", "Same.elm"), same.Replace("n + 0", "n + 0 + 0"))
        Assert.Contains("src/Same.elm", search false))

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

/// They need nothing of who wrote them, and a program with dictionaries has many: told at length they hide the rest.
[<Fact>]
let ``rules that are tested and not proved are told in few words`` () =
    let rules =
        """module Rules exposing (added, kept, never)

import Dict exposing (Dict)


added : String -> Dict String Int -> Bool
added name stock =
    Dict.member name (Dict.insert name 1 stock)


kept : String -> Dict String Int -> Bool
kept name stock =
    Dict.size (Dict.insert name 1 stock) >= Dict.size stock


never : Dict String Int -> Bool
never stock =
    requires Dict.size stock > 1000
    Dict.isEmpty stock
"""
    inProject [ "src/Stock.elm", stock strong; "checks/Rules.elm", rules ] (fun folder ->
        let code, output, _ = VerificationTests.invoke [ "check"; "--project"; folder ]
        Assert.Equal(0, code)
        Assert.Contains(
            "Tested but not proved, which is enough until a release (`dotelm prove` says why):\n"
            + "    checks/Rules.elm: 7, 12\n",
            output
        )
        // No case met what this one requires, so it says nothing yet.
        Assert.Contains("checks/Rules.elm:17:1: this rule was not checked", output)
        Assert.Contains("cases that were tried met the assumptions", output)
        Assert.Contains("OK: 2 rules proved, 2 rules tested but not proved, 1 rule NOT CHECKED.", output))

/// A program without a signature or its effects, in the shapes that a definition can have.
let private bare =
    "module Main exposing (main, twice)\n\nimport Task exposing (Task)\nimport Time\n\n\n"
    + "{-| The time. -}\nmain =\n    Time.now |> Task.map Time.posixToMillis\n\n\n"
    + "twice = do\n    first <- Time.now\n    second <- Time.now\n"
    + "    Task.succeed $\"ä😀 {Time.posixToMillis first + Time.posixToMillis second}\"\n\n\n"
    + "half n = n // 2\n"

let private whole =
    "module Main exposing (main, twice)\n\nimport Task exposing (Task)\nimport Time\n\n\n"
    + "{-| The time.\n-}\nmain : Task a Int\nmain =\n    needs Time\n    Time.now |> Task.map Time.posixToMillis\n\n\n"
    + "twice : Task a String\ntwice =\n    needs Time\n    do\n        first <- Time.now\n        second <- Time.now\n"
    + "        Task.succeed $\"ä😀 {Time.posixToMillis first + Time.posixToMillis second}\"\n\n\n"
    + "half : Int -> Int\nhalf n =\n    n // 2\n"

let private checking folder arguments =
    let code, output, errors = VerificationTests.invoke ([ "check"; "--alone"; "--project"; folder ] @ arguments)
    code, output + errors

[<Fact>]
let ``check asks for the lines that are missing, and --fix writes them`` () =
    inProject [ "src/Main.elm", bare ] (fun folder ->
        let code, said = checking folder []
        Assert.True((code = 1), said)
        for line in [ "half : Int -> Int"; "main : Task a Int"; "needs Time" ] do
            Assert.Contains(line, said)
        Assert.Contains($"To write the 5 missing lines: dotelm check --project {folder} --fix", said)
        let code, said = checking folder [ "--fix" ]
        Assert.True((code = 0), said)
        Assert.Contains("src/Main.elm: wrote 5 lines.", said)
        Assert.Equal(whole, File.ReadAllText(Path.Combine(folder, "src/Main.elm")))
        Assert.DoesNotContain("wrote", snd (checking folder [ "--fix" ])))

[<Fact>]
let ``a project can be warned of missing lines instead, and a program runs without them`` () =
    inProject [ "src/Main.elm", bare; "dotelm.json", "{ \"missingLines\": \"warn\" }" ] (fun folder ->
        let code, said = checking folder []
        Assert.True((code = 0), said)
        Assert.Contains(
            "src/Main.elm:18:1: warning: half without a signature. Add this line above it: half : Int -> Int",
            said
        )
        File.WriteAllText(Path.Combine(folder, "dotelm.json"), "{ \"missingLines\": \"error\" }")
        Assert.Equal(1, fst (checking folder []))
        let out = Path.Combine(folder, "program.dll")
        let code, output, errors = VerificationTests.invoke [ "build"; "--project"; folder; "--out"; out ]
        Assert.True((code = 0), output + errors))

[<Fact>]
let ``the tests can write the missing lines too`` () =
    inProject [ "src/Main.elm", "module Main exposing (half)\n\n\nhalf n =\n    n // 2\n" ] (fun folder ->
        VerificationTests.invoke [ "test"; "--project"; folder; "--fix" ] |> ignore
        Assert.Contains("half : Int -> Int\nhalf n", File.ReadAllText(Path.Combine(folder, "src/Main.elm"))))

[<Fact>]
let ``--fix leaves a file alone that has another error`` () =
    let wrong = bare + "\n\nbad = 1 + \"a\"\n"
    inProject [ "src/Main.elm", wrong ] (fun folder ->
        Assert.Equal(1, fst (checking folder [ "--fix" ]))
        Assert.Equal(wrong, File.ReadAllText(Path.Combine(folder, "src/Main.elm"))))
