/// The compiler that stays running for editors gives the answers of a new one.
module DotElm.Tests.StayingTests

open System
open System.IO
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private none: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = false
}

let private a = "src/A.elm", "module A exposing (..)\n\n\none : Int\none =\n    1\n"
let private b = "src/B.elm", "module B exposing (..)\n\nimport A\n\n\ntwo : Int\ntwo =\n    A.one + 1\n"
let private wrongB = fst b, (snd b).Replace("+ 1", "+ \"\\n\"")
let private otherA = fst a, (snd a).Replace("one : Int", "one : String").Replace("    1", "    \"\"\"x\ny\\\\\"\"\"")

/// The same question to one that stays and to a new one.
let private same (staying: Staying.Staying) library texts wanted =
    let expected =
        Native.said nowhere.Value library Project.Part.Program texts wanted |> Host.run |> Result.defaultWith failwith
    let actual = staying.Ask(library, texts, wanted) |> Host.run |> Result.defaultWith failwith
    Assert.Equal(expected, actual)
    actual

[<Fact>]
let ``one compiler answers after each edit as a new one does`` () =
    use staying = Staying.forEditors nowhere.Value
    let ask = same staying none
    Assert.Contains("two : Int", ask [ a; b ] "service --all-types")
    Assert.Contains("T0", ask [ a; wrongB ] "service src/B.elm")
    ask [ a; b ] "service src/B.elm" |> ignore
    ask [ otherA; b ] "service src/A.elm" |> ignore
    // B still imports what is gone.
    ask [ b ] "service" |> ignore
    ask [ a; b; "src/With Space.elm", "module C exposing (..)\n" ] "service" |> ignore
    ask [ a; b ] "editor hover src/B.elm 65" |> ignore
    ask [ a; b ] "editor search map" |> ignore
    ask [ a; wrongB ] "editor outline src/B.elm" |> ignore
    ask [ a; b ] "editor complete src/B.elm 70" |> ignore
    Assert.Equal((1, 10), staying.Work)

[<Fact>]
let ``it begins again when a library changed or much of the project`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-staying-"
    try
        let library = Path.Combine(folder.FullName, "greeting")
        let source = Path.Combine(library, "src", "Greeting.elm")
        Directory.CreateDirectory(Path.GetDirectoryName source) |> ignore
        File.WriteAllText(
            Path.Combine(library, "elm.json"),
            """{"type":"package","name":"author/greeting","version":"1.0.0","license":"MIT","summary":"Greets",
"elm-version":"0.19.0 <= v < 0.20.0","exposed-modules":["Greeting"],
"dependencies":{"elm/core":"1.0.0 <= v < 2.0.0"},"test-dependencies":{}}"""
        )
        let write kind value =
            File.WriteAllText(source, $"module Greeting exposing (word)\n\n\nword : {kind}\nword =\n    {value}\n")
        write "String" "\"hello\""
        let own = { none with Folders = [ library ] }
        let user =
            "src/User.elm",
            "module User exposing (..)\n\nimport Greeting\n\n\nmine : String\nmine =\n    Greeting.word\n"
        use staying = Staying.forEditors nowhere.Value
        Assert.Contains("mine : String", same staying own [ user ] "service --all-types")
        write "Int" "12345"
        Assert.Contains("T0", same staying own [ user ] "service")
        Assert.Equal((2, 2), staying.Work)
        let many = [
            for number in 1..30 ->
                $"src/M{number}.elm", $"module M{number} exposing (..)\n\n\nx : Int\nx =\n    {number}\n"
        ]
        same staying own (user :: many) "service" |> ignore
        same staying own (user :: many) "service" |> ignore
        Assert.Equal((3, 4), staying.Work)
    finally
        folder.Delete true

[<Fact>]
let ``after it was stopped the next question starts one`` () =
    let staying = Staying.forEditors nowhere.Value
    let ask () = same staying none [ a ] "service" |> ignore
    ask ()
    (staying :> IDisposable).Dispose()
    ask ()
    (staying :> IDisposable).Dispose()
    Assert.Equal((2, 2), staying.Work)

[<Fact>]
let ``what it can't answer goes to a new compiler`` () =
    use staying = Staying.forEditors nowhere.Value
    Assert.Contains("T0", same staying none [ a; wrongB ] "check")
    Assert.Equal((1, 0), staying.Work)
    same staying none [ a; wrongB ] "service" |> ignore
    Assert.Equal((1, 1), staying.Work)
