/// A slow device beside a fast scan: the logic says when to ask it, and the answer comes in a later scan.
[<Xunit.Collection "real time">]
module Example.Control.Tests.AskingTests

open System
open System.IO
open System.Text.RegularExpressions
open Axial
open DotElm.Control
open Equipment
open DotElm
open DotElm.Core
open Example.Control.Tests.ControlTests
open Xunit

/// The level is read in every scan. The temperature is asked for every two seconds, and again after one without answer.
let private tankText =
    """module Tank exposing (Inputs, Outputs, State, safe, scan, start)


type alias Inputs =
    { now : Int
    , level : Int
    , temperature : Maybe (Result String Int)
    }


type alias Outputs =
    { heater : Bool
    , askTemperature : Bool
    }


type Poll
    = Waiting Int
    | Asked Int


type Reading =
    invariant (Reading reading) -> reading.at >= 0 && reading.at <= 1000000000000
    | Reading { value : Int, at : Int }


type alias State =
    { poll : Poll
    , temperature : Maybe Reading
    }


start : State
start =
    { poll = Waiting 0, temperature = Nothing }


safe : Outputs
safe =
    { heater = False, askTemperature = False }


pollNext : Int -> Maybe answer -> Poll -> ( Poll, Bool )
pollNext now answer poll =
    case ( answer, poll ) of
        ( Just _, _ ) ->
            ( Waiting (now + 2000), False )

        ( Nothing, Waiting next ) ->
            if now >= next then
                ( Asked (now + 1000), True )

            else
                ( poll, False )

        ( Nothing, Asked giveUp ) ->
            if now >= giveUp then
                ( Asked (now + 1000), True )

            else
                ( poll, False )


isCold : Int -> Maybe Reading -> Bool
isCold now reading =
    case reading of
        Just (Reading { value, at }) ->
            value < 60 && now - at <= 5000

        Nothing ->
            False


scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    requires inputs.now >= 0 && inputs.now <= 1000000000000
    ensures not (Tuple.second result).heater || isCold inputs.now (Tuple.first result).temperature
    let
        ( poll, askTemperature ) =
            pollNext inputs.now inputs.temperature state.poll

        temperature =
            case inputs.temperature of
                Just (Ok value) ->
                    Just (Reading { value = value, at = inputs.now })

                _ ->
                    state.temperature
    in
    ( { poll = poll, temperature = temperature }
    , { heater = isCold inputs.now temperature, askTemperature = askTemperature }
    )
"""

let private mainText =
    """module Main exposing (main)

import Control
import Plant
import Tank
import Task exposing (Task)


main : Task String ()
main =
    Control.question |> Task.andThen control


control : Control.Question Int -> Task String ()
control temperature =
    Control.run
        { every = 100
        , limit = 50
        , keep = 10 * 60 * 1000
        , read = Task.map3 inputs Control.now Plant.level (Control.answer temperature)
        , scan = Tank.scan
        , write = write temperature
        , safe = Tank.safe
        , down = \_ -> []
        , retry = 0
        , start = Tank.start
        }


inputs : Int -> Int -> Maybe (Result String Int) -> Tank.Inputs
inputs now level temperature =
    { now = now, level = level, temperature = temperature }


write : Control.Question Int -> Tank.Outputs -> Task String ()
write temperature outputs =
    Plant.setHeater outputs.heater
        |> Task.andThen
            (\_ ->
                if outputs.askTemperature then
                    Control.ask temperature Plant.temperature

                else
                    Task.succeed ()
            )
"""

let private image = lazy (load (buildSources mainText tankText))

/// Runs until reading fails at a scan, and gives what each scan read and decided.
let private scansOf plant =
    let recordings = Recordings()
    let services = fromZero().With<IRecordings> recordings
    Assert.Equal(Some 1, run image.Value services plant never)
    lines (Assert.Single recordings.Saved)

let private endsAt scan count = if count = scan then Flow.fail "the end" else Flow.succeed ()
let private temperatures (scans: string list) =
    scans
    |> List.map (fun scan -> Regex.Match(scan, "temperature = (Nothing|Just \([^)]*\))").Groups[1].Value)
    |> List.indexed
    |> List.filter (fun (_, text) -> text.StartsWith "Just")

[<Fact>]
let ``a slow device does not hold up the scans, and its answer comes in a later one`` () =
    let plant = Pretend(read = endsAt 60, asked = (fun _ -> slow 300), temperatureAt = (fun _ -> 20L))
    let scans = scansOf plant |> List.tail
    Assert.Equal(58, scans.Length)
    // Asked in the first scan, and again two seconds after each answer.
    Assert.Equal<(int * string) list>([ 3, "Just (Ok 20)"; 26, "Just (Ok 20)"; 49, "Just (Ok 20)" ], temperatures scans)
    Assert.Contains("heater True", plant.Log)
    Assert.Equal("heater False", Seq.last plant.Log)

[<Fact>]
let ``a device that does not answer is asked again, and an answer to the old question is not taken for the new one``
    ()
    =
    let asked count = if count = 1 then slow 1500 else slow 200
    let plant = Pretend(read = endsAt 40, asked = asked, temperatureAt = (fun count -> if count = 1 then 99L else 20L))
    let scans = scansOf plant |> List.tail
    Assert.Equal<(int * string) list>([ 12, "Just (Ok 20)"; 34, "Just (Ok 20)" ], temperatures scans)

[<Fact>]
let ``a question that fails is an answer, and does not end the program`` () =
    let asked count = if count = 1 then Flow.fail "the meter is off" else Flow.succeed ()
    let plant = Pretend(read = endsAt 40, asked = asked, temperatureAt = (fun _ -> 20L))
    let scans = scansOf plant |> List.tail
    Assert.Equal((1, "Just (Err \\u0022the meter is off\\u0022)"), List.head (temperatures scans))
    Assert.Contains("heater True", plant.Log)

[<Fact>]
let ``a question that is still open does not keep the outputs from becoming safe`` () =
    // One connection for both, so the second scan cannot write. That ends the loop, and the question has to let go.
    let plant = Pretend(read = endsAt 5, asked = (fun _ -> slow 60_000), oneLine = true)
    let first = scansOf plant |> List.head
    Assert.Contains("Writing the outputs took longer than the limit", first)
    // Before the loop, in the first scan, and after it.
    Assert.Equal<string list>([ "heater False"; "heater False"; "heater False" ], List.ofSeq plant.Log)

[<Fact>]
let ``safe outputs that ask a device are safe all the same`` () =
    let tank =
        tankText.Replace("{ heater = False, askTemperature = False }", "{ heater = False, askTemperature = True }")
    let recordings = Recordings()
    let plant = Pretend(read = endsAt 5, asked = (fun _ -> slow 60_000))
    let services = fromZero().With<IRecordings> recordings
    Assert.Equal(Some 1, run (load (buildSources mainText tank)) services plant never)
    Assert.Contains("the end", List.head (lines (Assert.Single recordings.Saved)))
    Assert.Equal("heater False", Seq.last plant.Log)

[<Fact>]
let ``it is proved that an old temperature never heats`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm-asking-")
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder.FullName, "elm.json"), "{}")
        File.WriteAllText(Path.Combine(folder.FullName, "src/Tank.elm"), tankText)
        let prove = [ "prove"; "--project"; folder.FullName; "--format"; "json" ]
        let code, output, errors = capture prove
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Contains("scan/ensures1", output)
        // Without the look at the age it is not true, and that is found.
        File.WriteAllText(
            Path.Combine(folder.FullName, "src/Tank.elm"),
            tankText.Replace("{ heater = isCold inputs.now temperature,", "{ heater = temperature /= Nothing,")
        )
        let code, _, _ = capture prove
        Assert.NotEqual(0, code)
    finally
        folder.Delete true

[<Fact>]
let ``asking outside a loop says so`` () =
    let main =
        """module Main exposing (main)

import Control
import Plant
import Task exposing (Task)


main : Task String ()
main =
    Control.question |> Task.andThen (\place -> Plant.temperature |> Control.ask place)
"""
    let plant = Pretend()
    Assert.Equal(Some 1, run (load (buildSources main tankText)) simulated plant never)
