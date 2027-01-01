module DotElm.Tests.BoundaryTests

open System
open System.IO
open System.Threading
open DotElm
open DotElm.Core
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Generated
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
meter =
    pure
read : Meter -> Task x Int
note : String -> Task x ()
area : { width : Int, height : Int } -> Int
area =
    pure
apply : (a -> b) -> a -> b
apply =
    pure
slowly : a -> Task x a
refuse : x -> Task x a
"""
let private cycle =
    """foreign module Cycle exposing (Cycle, controller)

type Cycle state

controller : { initial : state, step : Float -> state -> state, period : Float, show : state -> String } -> Cycle state
controller =
    pure
"""
let private wrong =
    "foreign module Wrong exposing (number, missing, limited, placed)\n\n"
    + "number : Int -> Int\nnumber =\n    pure\n\nlimited : a -> a\nlimited =\n    pure\n\n"
    + "placed : Int -> Int\nplaced =\n    pure\n\nmissing : Int -> Int\nmissing =\n    pure\n"
let internal library =
    Map.ofList [ "elm.json", manifest; "src/Things.elm", things; "src/Cycle.elm", cycle; "src/Wrong.elm", wrong ]

let private writeFiles (folder: string) (files: Map<string, string>) =
    for KeyValue(path, text) in files do
        let full = Path.Combine(folder, path)
        Directory.CreateDirectory(Path.GetDirectoryName full) |> ignore
        File.WriteAllText(full, text)

let private folderOfFiles (name: string) (files: Map<string, string>) =
    let root = Directory.CreateTempSubdirectory("dotelm-things-")
    let folder = Path.Combine(root.FullName, name)
    writeFiles folder files
    root, folder

let private baseRoot =
    lazy
        (let root, folder = folderOfFiles "things" library
         AppDomain.CurrentDomain.ProcessExit.Add(fun _ -> Directory.Delete(root.FullName, true))
         folder)

let private baseLibrary = lazy (Libraries.withLibraries [ baseRoot.Value ] [ typeof<Meter>.Assembly ])

let private withLibraryOwn (files: Map<string, string>) (action: Native.Own -> 'answer) =
    let root, folder = folderOfFiles "things" files
    try
        action (Libraries.withLibraries [ folder ] [ typeof<Meter>.Assembly ])
    finally
        root.Delete true

let private problemsWith (library: Native.Own) (text: string) =
    Libraries.errorsWith library [ source "Main" text ]
    |> List.map (fun problem ->
        $"{problem.Path}:{problem.Range.Start.Line}:{problem.Range.Start.Column} {problem.Code} {problem.Expected} / {problem.Found}")

let private problems files text = withLibraryOwn files (fun library -> problemsWith library text)

let private load text =
    let image = Generated.finishedWith baseLibrary.Value [ source "Main" text ] "Main.main"
    (Generated.Running image).Program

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

[<Fact>]
let ``a fault inside an Elm task callback retains its Elm line`` () =
    let text =
        "module Main exposing (main)\nimport Task\nmain : Task.Task Never Int\nmain = Task.succeed 7 |> Task.map (\\n -> modBy 0 n)\n"
    let error = Assert.Throws<ElmFault>(fun () -> run (load text) Services.None |> ignore)
    Assert.True(error.StackTrace.Contains("src/Main.elm:line 4"), error.StackTrace)
    let frames = System.Diagnostics.StackTrace(error, true).GetFrames()
    Assert.Contains(
        frames,
        fun frame -> frame.GetFileName() = "vendor/elm-core/src/Task.elm" && frame.GetFileLineNumber() > 0
    )

[<Fact>]
let ``a foreign module has types and signatures only`` () =
    let says expected text =
        Assert.Equal<string list>(
            expected,
            problems
                (library.Add("src/Wrong.elm", "foreign module Wrong exposing (..)\n" + text))
                "module Main exposing (..)\nimport Wrong\nx = 1\n"
        )
    says [] "type Handle a\ntype alias Pair = ( Int, Int )\nopen : Pair -> Handle a\nopen = pure\n"
    says
        [ "things/src/Wrong.elm:4:1 R016 type or signature without a definition / definition" ]
        "f : Int -> Int\nf = pure\nf x = x\n"
    says
        [ "things/src/Wrong.elm:2:15 R016 type or signature without a definition / constructor 'Closed'" ]
        "type Handle = Closed | Open Int\n"
    says
        [ "things/src/Wrong.elm:2:5 R016 type with a .NET form / { x : Int }" ]
        "f : List { x : Int } -> Int\nf = pure\n"
    says [ "things/src/Wrong.elm:2:5 R016 type with a .NET form / { x : Int }" ] "f : Int -> { x : Int }\nf = pure\n"
    says
        [ "things/src/Wrong.elm:4:1 R004 unique top-level name / duplicate 'f'" ]
        "f : Int\nf = pure\nf : Int\nf = pure\n"
    says [ "things/src/Wrong.elm:2:5 R001 type in scope / unknown type 'Thing'" ] "f : Thing\n"

/// Elm calls it wherever it likes, so the claim has to be there to be seen and checked.
[<Fact>]
let ``a function of a foreign module gives a Task or says that it is pure`` () =
    let told text =
        problems
            (library.Add("src/Wrong.elm", "foreign module Wrong exposing (..)\nimport Task exposing (Task)\n" + text))
            "module Main exposing (..)\nimport Wrong\nx = 1\n"
    Assert.Empty(told "f : Int -> Int\nf =\n    pure\ng : Int -> Task x Int\nh : Int -> Cmd a\ni : Sub a\n")
    let neither = "R016 a Task, or pure below the signature / 'f' with neither"
    for answer in [ "Int"; "Int -> Int"; "Int -> a"; "Int -> Maybe (Task x a)"; "(Int -> Task x a) -> Int" ] do
        Assert.Equal<string list>([ $"things/src/Wrong.elm:3:1 {neither}" ], told $"f : {answer}\n")
    Assert.Equal<string list>(
        [ "things/src/Wrong.elm:4:5 R016 only a signature, as this function describes work / pure" ],
        told "f : Int -> Task x Int\nf = pure\n"
    )
    // The claim belongs to the signature right above it.
    Assert.Equal<string list>(
        [
            $"things/src/Wrong.elm:3:1 {neither}"
            "things/src/Wrong.elm:5:1 R016 type or signature without a definition / definition"
        ],
        told "f : Int\ng : Task x Int\nf = pure\n"
    )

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
let ``what a library depends on and exposes must be there`` () =
    let says (expected: string) files =
        let answer =
            withLibraryOwn files (fun library ->
                Native.said nowhere.Value library Project.Part.Everything [] "check" |> Host.run)
        let message =
            match answer with
            | Ok text -> [ for problem in Told.read text -> $"{problem.Path} {problem.Expected} / {problem.Found}" ]
            | Error problem -> [ problem ]
        Assert.Contains(expected, String.Join("\n", message))
    says
        "elm/core 2.0.0 <= v < 3.0.0 / 1.0.5"
        (library.Add("elm.json", manifest.Replace("1.0.0 <= v < 2.0.0", "2.0.0 <= v < 3.0.0")))
    says
        "demo/other 1.0.0 <= v < 2.0.0 / no such package"
        (library.Add("elm.json", manifest.Replace("elm/core", "demo/other")))
    says "source for exposed module Cycle / no such file" (library.Remove "src/Cycle.elm")
    says "a package's elm.json / no such file" (library.Remove "elm.json")
    says "a package's elm.json" (library.Add("elm.json", "{"))
    let broken = library.Add("src/Cycle.elm", "foreign module Cycle exposing (..)\nx : \n")
    let found = problems broken "module Main exposing (..)\nimport Cycle\nx = 1\n"
    Assert.Contains("things/src/Cycle.elm", Assert.Single found)

/// Published packages have old tests and examples among their files, which import what is not there.
[<Fact>]
let ``a module of a library that nothing exposed leads to is not read`` () =
    let old = library.Add("src/Old.elm", "module Old exposing (..)\n\nimport Nowhere\n\n\nold =\n    1 +\n")
    Assert.Empty(problems old "module Main exposing (..)\nx = 1\n")
    let used = old.Add("src/Cycle.elm", library["src/Cycle.elm"].Replace("exposing (", "exposing (Unknown, "))
    Assert.NotEmpty(problems used "module Main exposing (..)\nimport Cycle\nx = 1\n")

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
    let make text =
        let appSource = source "Main" text
        Assembled.withTexts "Program" nowhere.Value baseLibrary.Value [ appSource ] (textsOf [ appSource ])
    let says expected text =
        let refusal = Assert.Throws<Host.Mistaken>(fun () -> make text |> ignore)
        Assert.True(refusal.reason.Contains(expected: string), refusal.reason)
    let use' name = $"module Main exposing (main)\nimport Wrong\nimport Task\nmain = Task.succeed (Wrong.{name} 1)\n"
    says
        "demo/things@1.0.0 Wrong.number needs (int64) -> int64, and DotElm.Tests.Things.Things.Number is (string) -> int64."
        (use' "number")
    says
        "demo/things@1.0.0 Wrong.limited takes any type, and DotElm.Tests.Things.Things.Limited limits T with a constraint."
        (use' "limited")
    says
        "demo/things@1.0.0 Wrong.placed needs (int64) -> int64, and DotElm.Tests.Things.Things.Placed is (int64, System.Int32, System.Int32) -> int64."
        (use' "placed")
    says "No library provides demo/things@1.0.0 Wrong.missing." (use' "missing")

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
let TimeEveryDuplicateIntervalTest () =
    let text =
        header
        + """
import Platform

main : Program () Int String
main =
    Platform.worker
        { init = \_ -> ( 0, Cmd.none )
        , update = update
        , subscriptions = subscriptions
        }

update message count =
    if message == "done" then
        ( count, Cmd.none )
    else
        ( count + 1, Task.perform (always "done") (Things.note message) )

subscriptions count =
    if count == 0 then
        Sub.batch [ Time.every 10 (always "first"), Time.every 10 (always "second") ]
    else
        Sub.none
"""
    Assert.Equal<string list>([ "first"; "second" ], notes text)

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
