/// The building blocks of `Control.Logic`, used by a project as anyone would.
module Example.Control.Tests.LogicTests

open System.IO
open Example.Control.Tests.ControlTests
open Xunit

let private pump =
    """module Pump exposing (State, scan)

import Control.Logic as Logic


type alias State =
    { pressureTimer : Logic.Timer, running : Bool }


type alias Inputs =
    { now : Int, pressure : Bool, start : Bool, stop : Bool }


scan : Inputs -> State -> ( State, Bool )
scan inputs state =
    ensures not (Tuple.second result) || (inputs.pressure && not inputs.stop)
    let
        ( timer, isReady ) =
            Logic.onDelay 3000 inputs.now inputs.pressure state.pressureTimer

        running =
            Logic.latch { set = inputs.start, reset = inputs.stop || not isReady } state.running
    in
    ( { pressureTimer = timer, running = running }, running )
"""

/// Each line is a scan. `over` gives a block one input after the other, and collects what it puts out.
let private spec =
    """module Spec exposing (suite)

import Control.Logic as Logic
import Expect
import Pump
import Test exposing (Test, describe, test)


over : (input -> state -> ( state, output )) -> state -> List input -> List output
over block start inputs =
    let
        step input ( state, outputs ) =
            block input state |> Tuple.mapSecond (\output -> output :: outputs)
    in
    inputs |> List.foldl step ( start, [] ) |> Tuple.second |> List.reverse


{-| The input in scans that are 10 ms apart: `I` is on.
-}
scans : String -> List ( Int, Bool )
scans text =
    String.toList text |> List.indexedMap (\place letter -> ( place * 10, letter == 'I' ))


shown : List Bool -> String
shown outputs =
    outputs |> List.map (\isOn -> if isOn then 'I' else '.') |> String.fromList


timeline : (Int -> Bool -> state -> ( state, Bool )) -> state -> String -> String
timeline block start inputs =
    scans inputs |> over (\( now, isOn ) -> block now isOn) start |> shown


suite : Test
suite =
    describe "the building blocks"
        [ test "an on-delay of 30 ms begins anew after a gap" <|
            \_ -> timeline (Logic.onDelay 30) Nothing ".II.IIIIII..I" |> Expect.equal ".......III..."
        , test "an off-delay of 30 ms stays on over a gap" <|
            \_ -> timeline (Logic.offDelay 30) Nothing ".I..I......" |> Expect.equal ".IIIIII...."
        , test "a pulse of 30 ms comes once for each time the input comes on" <|
            \_ -> timeline (Logic.pulse 30) Logic.noPulse ".I.....IIIIIIII..I" |> Expect.equal ".III...III.......I"
        , test "a pulse is not made longer, and one that is hidden by another is lost" <|
            \_ -> timeline (Logic.pulse 30) Logic.noPulse ".I.IIII..I" |> Expect.equal ".III.....I"
        , test "a button counts once each time it is pressed and released" <|
            \_ ->
                ( timeline (\_ -> Logic.rising) False "..II.III", timeline (\_ -> Logic.falling) False "..II.III" )
                    |> Expect.equal ( "..I..I..", "....I..." )
        , test "4 to 20 mA are 0 to 100 %, and less than 3.6 mA is a broken wire" <|
            \_ ->
                let
                    percent =
                        Logic.scaled { low = 4000, high = 20000, from = 0, to = 100 }
                in
                [ 0, 3599, 3600, 4000, 12000, 20000, 21000 ]
                    |> List.map (Logic.unlessBroken 3600 >> Maybe.map percent)
                    |> Expect.equal [ Nothing, Nothing, Just 0, Just 0, Just 50, Just 100, Just 100 ]
        , test "a ramp arrives, up and down" <|
            \_ ->
                [ 12, 12, 12, 0, 0, 0 ]
                    |> over (\wanted speed -> let next = Logic.ramp 5 wanted speed in ( next, next )) 0
                    |> Expect.equal [ 5, 10, 12, 7, 2, 0 ]
        , test "a filter arrives too, although it counts in whole numbers" <|
            \_ ->
                List.repeat 40 100
                    |> over (\raw level -> let next = Logic.smooth 8 raw level in ( next, next )) 0
                    |> List.reverse
                    |> List.head
                    |> Expect.equal (Just 100)
        , test "a pump starts once its pressure has held for 3 s" <|
            \_ ->
                [ 0, 2999, 3000, 3001 ]
                    |> over (\now -> Pump.scan { now = now, pressure = True, start = True, stop = now > 3000 })
                        { pressureTimer = Nothing, running = False }
                    |> Expect.equal [ False, False, True, False ]
        ]
"""

let private checkedWith (files: (string * string) list) =
    let folder = Directory.CreateTempSubdirectory("dotelm-logic-")
    try
        let elm =
            """{ "type": "application", "source-directories": [ "src" ], "elm-version": "0.19.1",
  "dependencies": { "direct": { "elm/core": "1.0.5", "dotelm/control": "1.0.0" }, "indirect": {} },
  "test-dependencies": { "direct": { "elm-explorations/test": "1.2.1" }, "indirect": {} } }"""
        for name, text in ("elm.json", elm) :: files do
            let path = Path.Combine(folder.FullName, name)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        capture [ "check"; "--alone"; "--project"; folder.FullName ]
    finally
        folder.Delete true

[<Fact>]
let ``the blocks do in time what those of a PLC do, and prove the rule of a pump`` () =
    let code, output, errors = checkedWith [ "src/Pump.elm", pump; "tests/Spec.elm", spec ]
    Assert.True((code = 0), output + errors)
    Assert.Contains("9 tests passed", output)

[<Fact>]
let ``limits the wrong way round, and a step that may be anything, are refused`` () =
    let wrong =
        """module Wrong exposing (percent, speed)

import Control.Logic as Logic


percent : Int -> Int
percent raw =
    Logic.scaled { low = 20000, high = 4000, from = 0, to = 100 } raw


speed : Int -> Int -> Int
speed step before =
    Logic.ramp step 100 before
"""
    // The project has no rule of its own, and its test passes.
    let spec =
        """module Spec exposing (suite)

import Expect
import Test exposing (Test, test)
import Wrong


suite : Test
suite =
    test "slowly" (\_ -> Wrong.speed 5 0 |> Expect.equal 5)
"""
    let code, output, errors = checkedWith [ "src/Wrong.elm", wrong; "tests/Spec.elm", spec ]
    Assert.Equal(1, code)
    Assert.Contains("range.low < range.high", output + errors)
    Assert.Contains("step >= 0", output + errors)
