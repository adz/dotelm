module DotElm.Tests.BoundaryTests

open System
open System.Threading
open DotElm
open DotElm.Core
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Tests.Things
open DotElm.Tests.Libraries
open Xunit

let private manifest =
    """{ "type": "package", "name": "demo/things", "version": "1.0.0", "exposed-modules": [ "Things", "Cycle", "Wrong" ],
    "elm-version": "0.19.0 <= v < 0.20.0", "dependencies": { "elm/core": "1.0.0 <= v < 2.0.0" } }"""
let private things =
    """foreign module Things exposing (Meter, meter, read, note, area, apply, slowly, refuse)

import Task exposing (Task)

type Meter

meter : Int -> Meter
read : Meter -> Task x Int
note : String -> Task x ()
area : { width : Int, height : Int } -> Int
apply : (a -> b) -> a -> b
slowly : a -> Task x a
refuse : x -> Task x a
"""
let private cycle =
    """foreign module Cycle exposing (Cycle, controller)

type Cycle state

controller : { initial : state, step : Float -> state -> state, period : Float, show : state -> String } -> Cycle state
"""
let private wrong =
    "foreign module Wrong exposing (number, missing, limited, placed)\n\nnumber : Int -> Int\n\nlimited : a -> a\n\nplaced : Int -> Int\n\nmissing : Int -> Int\n"
let internal library =
    Map.ofList [ "elm.json", manifest; "src/Things.elm", things; "src/Cycle.elm", cycle; "src/Wrong.elm", wrong ]
let private assemblies = lazy Library.load [ typeof<Order>.Assembly; typeof<Meter>.Assembly ]
let private extended files = build (Libraries.files ()) |> Bootstrap.extend "things" files
let private catalog =
    lazy
        (match extended library with
         | Ok found -> found
         | Error problems -> failwith (Diagnostics.text problems))

let private app text = { Id = { Package = "app"; Name = [ "Main" ] }; Path = "src/Main.elm"; Text = text }
let private make text =
    let snapshot, reply = Session.empty catalog.Value |> Session.update 1L [ Session.Replace(app text) ]
    Assert.Equal("", Diagnostics.text reply.Diagnostics)
    Build.run
        "Program"
        assemblies.Value
        catalog.Value
        snapshot
        reply.Interfaces
        []
        (Some { Module = (app "").Id; Name = "main" })
let private load text =
    match make text with
    | Error problems -> failwith (String.Join("\n", problems))
    | Ok image ->
        match Generated.verify image with
        | [] -> ()
        | problems -> failwith (String.Join("\n", problems))
        Generated.Running(image).Program
let private run (image: ElmImage) (services: Services) =
    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 60.)
    Host.Run(image, services, stop.Token).GetAwaiter().GetResult()
let private start = 1_700_000_000_000.
/// What a program notes down, with a clock that skips the waiting.
let private notes text =
    let image = load text
    let notes = Notes()
    Assert.Equal(0, run image (Services.None.With<IClock>(SimulatedClock start).With<INotes> notes))
    List.ofSeq notes.Lines
let private header =
    "module Main exposing (main)\nimport Task exposing (Task)\nimport Things\nimport Time\nimport Process\n"
let private problems (files: Map<string, string>) text =
    match extended files with
    | Error problems -> problems
    | Ok catalog -> (Session.check [ app text ] catalog).Diagnostics
    |> List.map (fun problem ->
        $"{problem.Path}:{problem.Range.Start.Line}:{problem.Range.Start.Column} {problem.Code} {problem.Expected} / {problem.Found}")

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``a fault inside an Elm task callback retains its Elm line`` development =
    let text =
        "module Main exposing (main)\nimport Task\nmain : Task.Task Never Int\nmain = Task.succeed 7 |> Task.map (\\n -> modBy 0 n)\n"
    let check image =
        let error = Assert.Throws<ElmFault>(fun () -> run image Services.None |> ignore)
        Assert.True(error.StackTrace.Contains("src/Main.elm:line 4"), error.StackTrace)
        let frames = System.Diagnostics.StackTrace(error, true).GetFrames()
        Assert.Contains(
            frames,
            fun frame -> frame.GetFileName() = "vendor/elm-core/src/Task.elm" && frame.GetFileLineNumber() > 0
        )
    if development then
        let snapshot, reply = Session.empty catalog.Value |> Session.update 1L [ Session.Replace(app text) ]
        Assert.Empty reply.Diagnostics
        match
            Build.incremental
                "Program"
                assemblies.Value
                catalog.Value
                snapshot
                reply.Interfaces
                []
                (Some { Module = (app "").Id; Name = "main" })
                Build.empty
                false
                false
        with
        | Error problems -> failwith (String.Join("\n", problems))
        | Ok(_, bundle, _) ->
            for KeyValue(_, bytes) in bundle.Assemblies do
                Assert.Empty(Generated.verifyReferences bundle.Assemblies bytes)
            use loaded = Incremental.load bundle
            check loaded.Image
    else
        check (load text)

[<Fact>]
let ``a foreign module has types and signatures only`` () =
    let says expected text =
        Assert.Equal<string list>(
            expected,
            problems
                (library.Add("src/Wrong.elm", "foreign module Wrong exposing (..)\n" + text))
                "module Main exposing (..)\nx = 1\n"
        )
    says [] "type Handle a\ntype alias Pair = ( Int, Int )\nopen : Pair -> Handle a\n"
    says
        [ "things/src/Wrong.elm:3:1 R016 type or signature without a definition / definition" ]
        "f : Int -> Int\nf x = x\n"
    says
        [ "things/src/Wrong.elm:2:15 R016 type or signature without a definition / constructor 'Closed'" ]
        "type Handle = Closed | Open Int\n"
    says [ "things/src/Wrong.elm:2:5 R016 type with a .NET form / { x : Int }" ] "f : List { x : Int } -> Int\n"
    says [ "things/src/Wrong.elm:2:5 R016 type with a .NET form / { x : Int }" ] "f : Int -> { x : Int }\n"
    says [ "things/src/Wrong.elm:3:1 R004 unique top-level name / duplicate 'f'" ] "f : Int\nf : Int\n"
    says [ "things/src/Wrong.elm:2:5 R001 type in scope / unknown type 'Thing'" ] "f : Thing\n"

[<Fact>]
let ``an application cannot have one, and can still use the word`` () =
    Assert.Equal<string list>(
        [ "src/Main.elm:1:1 R010 ordinary application module / foreign module" ],
        problems library "foreign module Main exposing (x)\nx : Int\n"
    )
    Assert.Equal<string list>([], problems library "module Main exposing (..)\nforeign = 1\nuse = foreign + 1\n")
    // Only a foreign module has types without constructors.
    Assert.Equal<string list>(
        [ "src/Main.elm:3:1 P001 = / end of input" ],
        problems library "module Main exposing (..)\ntype Handle\n"
    )

[<Fact>]
let ``a foreign module prints as it was written`` () =
    let tree text =
        match Parser.parseModule text with
        | Ok tree -> tree
        | Error errors -> failwith (string errors.Head)
    let printed = Printer.printModule (tree things)
    Assert.Contains("foreign module Things", printed)
    Assert.Equal(printed, Printer.printModule (tree printed))

[<Fact>]
let ``what a library depends on and exposes must be there`` () =
    let says (expected: string) files =
        Assert.Contains(expected, String.Join("\n", problems files "module Main exposing (..)\nx = 1\n"))
    says
        "elm/core 2.0.0 <= v < 3.0.0 / 1.0.5"
        (library.Add("elm.json", manifest.Replace("1.0.0 <= v < 2.0.0", "2.0.0 <= v < 3.0.0")))
    says
        "demo/other 1.0.0 <= v < 2.0.0 / no such package"
        (library.Add("elm.json", manifest.Replace("elm/core", "demo/other")))
    says "source for exposed module Cycle / no such file" (library.Remove "src/Cycle.elm")
    says "a package's elm.json / no such file" (library.Remove "elm.json")
    says "a package's elm.json" (library.Add("elm.json", "{"))
    says "things/src/Cycle.elm" (library.Add("src/Cycle.elm", "foreign module Cycle exposing (..)\nx : \n"))

/// Published packages have old tests and examples among their files, which import what is not there.
[<Fact>]
let ``a module of a library that nothing exposed leads to is not read`` () =
    let old = library.Add("src/Old.elm", "module Old exposing (..)\n\nimport Nowhere\n\n\nold =\n    1 +\n")
    Assert.Empty(problems old "module Main exposing (..)\nx = 1\n")
    let used = old.Add("src/Cycle.elm", library["src/Cycle.elm"].Replace("exposing (", "exposing (Unknown, "))
    Assert.NotEmpty(problems used "module Main exposing (..)\nx = 1\n")

[<Fact>]
let ``a main whose type is partly open runs`` () =
    for value in [ "1 + 2"; "[]"; "\\_ -> 1"; "( 1, max 1 2 )" ] do
        Assert.Equal(
            0,
            run (load $"module Main exposing (main)\nimport Task\nmain = Task.succeed ({value})\n") Services.None
        )

[<Fact>]
let ``foreign functions and types work as Elm's own do`` () =
    Assert.Equal<string list>(
        [ "4002"; "7"; "<meter at 5>"; "True"; "[2,3]" ],
        notes (
            header
            + """
main : Task Never ()
main =
    [ String.fromInt (Things.area { width = 4, height = 2 })
    , String.fromInt (Things.apply (\x -> x + 1) 6)
    , Debug.toString (Things.meter 5)
    , Debug.toString (Things.meter 5 == Things.meter 5)
    , Debug.toString (List.map (Things.apply ((+) 1)) [ 1, 2 ])
    ]
        |> List.map Things.note
        |> Task.sequence
        |> Task.map (\_ -> ())
"""
        )
    )

[<Fact>]
let ``tasks succeed, fail, recover and wait`` () =
    Assert.Equal<string list>(
        [ "6"; "Err \"no\""; "recovered no"; "Ok 3"; "1500" ],
        notes (
            header
            + """
say : a -> Task x ()
say value = Things.note (Debug.toString value)

result : Task x a -> Task y (Result x a)
result task = task |> Task.map Ok |> Task.onError (Err >> Task.succeed)

main : Task String ()
main =
    Things.read (Things.meter 5)
        |> Task.andThen say
        |> Task.andThen (\_ -> result (Task.map2 (+) (Things.refuse "no") (Things.slowly 1)))
        |> Task.andThen say
        |> Task.andThen (\_ -> Things.refuse "no" |> Task.onError (\text -> Things.note ("recovered " ++ text)))
        |> Task.andThen (\_ -> result (Things.slowly 3))
        |> Task.andThen (\found -> say (Result.mapError never found))
        |> Task.andThen (\_ -> Time.now)
        |> Task.andThen (\before -> Process.sleep 1500 |> Task.andThen (\_ -> Time.now) |> Task.map (\after -> Time.posixToMillis after - Time.posixToMillis before))
        |> Task.andThen say
"""
        )
    )

[<Fact>]
let ``a failed task gives its error, and the exit code 1`` () =
    let image = load (header + "main : Task String ()\nmain = Things.refuse \"no\"\n")
    Assert.Equal(1, run image Services.None)

[<Fact>]
let ``a long chain of tasks needs no stack`` () =
    Assert.Equal<string list>(
        [ "200000" ],
        notes (
            header
            + """
count : Int -> Task x Int
count n = if n == 100000 then Task.succeed n else Task.succeed (n + 1) |> Task.andThen count

left : Int -> Task x Int -> Task x Int
left n task = if n == 0 then task else left (n - 1) (Task.andThen (\x -> Task.succeed (x + 1)) task)

main : Task x ()
main = Task.map2 (+) (count 0) (left 100000 (Task.succeed 0)) |> Task.andThen (String.fromInt >> Things.note)
"""
        )
    )

[<Fact>]
let ``a missing service is found before anything runs`` () =
    let text =
        header
        + """
first : Task x ()
first = Debug.log "ran" (Things.note "first")

main : Task x ()
main =
    first
        |> Task.andThen (\_ -> if False then Process.sleep 10 else Task.succeed ())
"""
    let image = load text
    let notes = Notes()
    let error = Assert.Throws<MissingServices>(fun () -> run image (Services.None.With<INotes> notes) |> ignore)
    Assert.Empty notes.Lines
    Assert.Equal(
        "src/Main.elm:13:46: B001: expected a service of type DotElm.Core.IClock for Elm.Kernel.Process.sleep; found none. Add one with services.With<IClock>(...).",
        error.Message
    )
    let both = Assert.Throws<MissingServices>(fun () -> run image Services.None |> ignore)
    Assert.Equal(2, both.Needs.Count)
    Assert.Contains("\nsrc/Main.elm:8:", both.Message)
    Assert.Contains("for Things.note; found none.", both.Message)
    // What the program cannot reach is not asked for.
    Assert.Empty((load (header + "main : Task x ()\nmain = Task.succeed ()\n\nunused = Things.note \"x\"\n")).Needs)

[<Fact>]
let ``a library's code must have the type its signature says`` () =
    let says expected text =
        match make text with
        | Ok _ -> failwith "this should not have been made"
        | Error problems -> Assert.Equal<string list>(expected, problems)
    let use' name = $"module Main exposing (main)\nimport Wrong\nimport Task\nmain = Task.succeed (Wrong.{name} 1)\n"
    says
        [
            "demo/things@1.0.0 Wrong.number needs (System.Int64) -> System.Int64, and Things.Number is (System.String) -> System.Int64."
        ]
        (use' "number")
    says
        [ "demo/things@1.0.0 Wrong.limited takes any type, and Things.Limited limits T with a constraint." ]
        (use' "limited")
    says
        [
            "demo/things@1.0.0 Wrong.placed needs (System.Int64) -> System.Int64, and Things.Placed is (System.Int64, System.Int32, System.Int32) -> System.Int64."
        ]
        (use' "placed")
    says [ "No library provides demo/things@1.0.0 Wrong.missing." ] (use' "missing")
    says
        [ "Main.main is not something that runs. Give it a type that a library can run, such as a program or a task." ]
        "module Main exposing (main)\nmain = 1\n"

let private counter =
    header
    + """
import Platform

type Msg = Tick Time.Posix | Slept Int | Done

type alias Model = { ticks : Int, left : Int }

init : () -> ( Model, Cmd Msg )
init _ =
    ( { ticks = 0, left = 2 }
    , Cmd.batch
        [ say "init"
        , Task.perform (\_ -> Slept 1) (Process.sleep 250)
        , Cmd.map (\n -> Slept (n * 10)) (Task.perform identity (Process.sleep 150 |> Task.map (\_ -> 2)))
        ]
    )

say : String -> Cmd Msg
say text = Task.perform (\_ -> Done) (Things.note text)

update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Tick time ->
            ( { model | ticks = model.ticks + 1 }, say ("tick " ++ String.fromInt (modBy 100000 (Time.posixToMillis time))) )

        Slept n ->
            ( { model | left = model.left - 1 }, say ("slept " ++ String.fromInt n) )

        Done ->
            ( model, Cmd.none )

subscriptions : Model -> Sub Msg
subscriptions model =
    if model.left > 0 then Sub.map Tick (Time.every 100 identity) else Sub.none

main : Program () Model Msg
main = Platform.worker { init = init, update = update, subscriptions = subscriptions }
"""

[<Fact>]
let ``a program gets its messages in order, and ends when nothing more can happen`` () =
    let expected = [ "init"; "tick 100"; "slept 20"; "tick 200"; "slept 1" ]
    Assert.Equal<string list>(expected, notes counter)
    // The same image, again: a run leaves nothing behind.
    let image = load counter
    for _ in 1..2 do
        let notes = Notes()
        run image (Services.None.With<IClock>(SimulatedClock start).With<INotes> notes) |> ignore
        Assert.Equal<string list>(expected, List.ofSeq notes.Lines)

[<Fact>]
let ``a program of another shape runs through the same host`` () =
    Assert.Equal<string list>(
        [ "20.5"; "61"; "121.5" ],
        notes
            """module Main exposing (main)
import Cycle exposing (Cycle)

main : Cycle Float
main = Cycle.controller { initial = 0, step = \time total -> total + time + 0.5, period = 20, show = String.fromFloat }
"""
    )

[<Fact>]
let ``timers for one moment go off in the order they were set, after real work`` () =
    let text =
        header
        + """
import Platform

main : Program () () ()
main =
    Platform.worker
        { init = \_ ->
            ( ()
            , Cmd.batch
                [ after "first" (Process.sleep 5)
                , after "second" (Process.sleep 5)
                , after "third" (Process.sleep 5)
                , after "sooner" (Process.sleep 4)
                , after "real work" (Things.slowly ())
                ]
            )
        , update = \_ _ -> ( (), Cmd.none )
        , subscriptions = \_ -> Sub.none
        }

after name task = Task.perform identity (task |> Task.andThen (\_ -> Things.note name))
"""
    Assert.Equal<string list>([ "real work"; "sooner"; "first"; "second"; "third" ], notes text)

[<Fact>]
let ``random numbers come from the clock a run is given`` () =
    let text =
        header
        + """
import Platform
import Random

main : Program () () Int
main =
    Platform.worker
        { init = \_ -> ( (), Cmd.batch [ Random.generate identity (Random.int 1 1000000), Random.generate identity (Random.int 1 1000000) ] )
        , update = \n _ -> ( (), if n == 0 then Cmd.none else Task.perform (\_ -> 0) (Things.note (String.fromInt n)) )
        , subscriptions = \_ -> Sub.none
        }
"""
    let image = load text
    let from time =
        let notes = Notes()
        Assert.Equal(0, run image (Services.None.With<IClock>(SimulatedClock time).With<INotes> notes))
        List.ofSeq notes.Lines
    let first = from start
    Assert.Equal(2, (List.distinct first).Length)
    Assert.Equal<string list>(first, from start)
    Assert.NotEqual<string list>(first, from (start + 1.))

[<Fact>]
let ``a program can be stopped while it waits`` () =
    let image = load (header + "main : Task x ()\nmain = Process.sleep 100000\n")
    use stop = new CancellationTokenSource(50)
    Assert.ThrowsAny<OperationCanceledException>(fun () ->
        Host.Run(image, Services.None.With<IClock>(SystemClock()), stop.Token).GetAwaiter().GetResult() |> ignore)
    |> ignore

[<Fact>]
let ``a killed process does nothing more`` () =
    Assert.Equal<string list>(
        [ "killed"; "end" ],
        notes (
            header
            + """
main : Task x ()
main =
    Process.spawn (Process.sleep 100 |> Task.andThen (\_ -> Things.note "too late"))
        |> Task.andThen (\id -> Process.sleep 50 |> Task.andThen (\_ -> Process.kill id))
        |> Task.andThen (\_ -> Things.note "killed")
        |> Task.andThen (\_ -> Process.sleep 100)
        |> Task.andThen (\_ -> Things.note "end")
"""
        )
    )
