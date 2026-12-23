/// `dotelm replay`: a control program's recording again, with the logic as it is now.
module DotElm.Tests.ReplayTests

open System
open System.IO
open System.Text.Json
open DotElm.Cli
open Xunit

let private invoke arguments = Screen.capture (fun () -> Program.main (List.toArray arguments))

let private tankSource = File.ReadAllText(Path.Combine(Libraries.root, "builtin/new/control/src/Tank.elm"))

let private project (source: string) (action: string -> unit) =
    let folder = Directory.CreateTempSubdirectory("dotelm-replay-")
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder.FullName, "elm.json"), "{}")
        File.WriteAllText(Path.Combine(folder.FullName, "src/Tank.elm"), source)
        action folder.FullName
    finally
        folder.Delete true

let private quoted (value: string) = JsonSerializer.Serialize value

let private at (number: int) = $"2026-01-01T00:00:{number:D2}.000Z"

let private tankInputs level temperature stopPressed =
    $"{{ level = {level}, stopPressed = {stopPressed}, temperature = {temperature} }}"

let private tankOutputs heater inlet = $"{{ heater = {heater}, inlet = {inlet} }}"

let private scanLine time inputs outputs =
    let fields = $"\"time\":{quoted time},\"inputs\":{quoted inputs}"
    let decided =
        match outputs with
        | Some value -> $",\"outputs\":{quoted value}"
        | None -> ""
    "{" + fields + decided + "}"

let private writeRecording folder start (scans: (string * string * string option) list) =
    let first = "{\"recording\":1,\"ended\":\"fault\",\"start\":" + quoted start + "}"
    let lines = first :: [ for time, inputs, outputs in scans -> scanLine time inputs outputs ]
    let path = Path.Combine(folder, "test.recording.jsonl")
    File.WriteAllLines(path, lines)
    path

let private goodScans count = [
    for number in 1..count -> at number, tankInputs 70 50 "False", Some(tankOutputs "True" "False")
]

[<Fact>]
let ``the same logic decides the same in all 38 scans`` () =
    project tankSource (fun folder ->
        let file = writeRecording folder "{ filling = False, heating = False }" (goodScans 38)
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Equal("The logic decides the same in all 38 scans.\n", output)
        Assert.Equal("", errors))

[<Fact>]
let ``a changed threshold gives the first differing scan and both outputs`` () =
    let changed = tankSource.Replace("inputs.level < 60 ||", "inputs.level < 50 ||")
    project changed (fun folder ->
        let stops = [ for number in 1..5 -> at number, tankInputs 70 60 "True", Some(tankOutputs "False" "False") ]
        let sixth = at 6, tankInputs 55 50 "False", Some(tankOutputs "True" "True")
        let seventh = at 7, tankInputs 55 50 "False", Some(tankOutputs "True" "False")
        let file = writeRecording folder "{ filling = False, heating = False }" (stops @ [ sixth; seventh ])
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Scan 6 at 2026-01-01T00:00:06.000Z differs.", output)
        Assert.Contains("State before: { filling = False, heating = False }", output)
        Assert.Contains("Inputs: { level = 55, stopPressed = False, temperature = 50 }", output)
        Assert.Contains("then: { heater = True, inlet = True }", output)
        Assert.Contains("now: { heater = True, inlet = False }", output)
        Assert.Equal("", errors))

[<Fact>]
let ``a fault in a scan says where and when, with its inputs and state`` () =
    let faulty =
        tankSource.Replace(
            "if inputs.stopPressed then",
            "if (if inputs.level == 99 then 9223372036854775807 + 1 else 0) == 0 && inputs.stopPressed then"
        )
    project faulty (fun folder ->
        let scans = [
            at 1, tankInputs 70 50 "False", Some(tankOutputs "True" "False")
            at 2, tankInputs 70 50 "False", Some(tankOutputs "True" "False")
            at 3, tankInputs 99 50 "False", Some(tankOutputs "True" "False")
            at 4, tankInputs 70 50 "False", Some(tankOutputs "True" "False")
        ]
        let file = writeRecording folder "{ filling = False, heating = False }" scans
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Scan 3 at 2026-01-01T00:00:03.000Z", output)
        Assert.Contains("State before: { filling = False, heating = True }", output)
        Assert.Contains("Inputs: { level = 99, stopPressed = False, temperature = 50 }", output)
        Assert.Contains("F001", output)
        Assert.Contains("Tank.scan", output)
        Assert.Contains("src/Tank.elm", output)
        Assert.Equal("", errors))

[<Fact>]
let ``a scan recorded without outputs that now decides says the program failed here`` () =
    project tankSource (fun folder ->
        let scans = [
            at 1, tankInputs 70 50 "False", Some(tankOutputs "True" "False")
            at 2, tankInputs 70 50 "False", None
        ]
        let file = writeRecording folder "{ filling = False, heating = False }" scans
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("the recorded program failed here; now it decides { heater = True, inlet = False }", output)
        Assert.Contains("Scan 2", output)
        Assert.Equal("", errors))

[<Fact>]
let ``a missing recording or one that is not a recording is one sentence and exit two`` () =
    project tankSource (fun folder ->
        let missing = Path.Combine(folder, "gone.recording.jsonl")
        let code, output, errors = invoke [ "replay"; missing; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.Equal(2, code)
        Assert.Contains("gone.recording.jsonl", errors)
        Assert.DoesNotContain("Exception", output + errors)
        let broken = Path.Combine(folder, "broken.recording.jsonl")
        File.WriteAllText(broken, "not json\n")
        let code, output, errors = invoke [ "replay"; broken; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.Equal(2, code)
        Assert.Contains("not a recording", errors)
        Assert.DoesNotContain("Exception", output + errors))

[<Fact>]
let ``a logic that is missing or has another type is one sentence and exit two`` () =
    project tankSource (fun folder ->
        let file = writeRecording folder "{ filling = False, heating = False }" (goodScans 1)
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.missing" ]
        Assert.Equal(2, code)
        Assert.Contains("Tank.missing", output + errors)
        Assert.DoesNotContain("Exception", output + errors)
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.start" ]
        Assert.Equal(2, code)
        Assert.Contains("Tank.start", output + errors)
        Assert.DoesNotContain("Exception", output + errors))

[<Fact>]
let ``a value that is no Elm literal here is named and exit two`` () =
    project tankSource (fun folder ->
        for bad in [ "<function>"; "<internals>"; "NaN"; "Infinity" ] do
            let scans = [ at 1, bad, Some(tankOutputs "True" "False") ]
            let file = writeRecording folder "{ filling = False, heating = False }" scans
            let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
            Assert.Equal(2, code)
            Assert.Contains(bad, output + errors)
            Assert.DoesNotContain("Exception", output + errors))

[<Fact>]
let ``a constructor that is not in scope is named and exit two`` () =
    project tankSource (fun folder ->
        let scans = [ at 1, "Widget 1", Some(tankOutputs "True" "False") ]
        let file = writeRecording folder "{ filling = False, heating = False }" scans
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.Equal(2, code)
        Assert.Contains("Widget", output + errors)
        Assert.DoesNotContain("Exception", output + errors))

let private customSource =
    """module Tank exposing (Inputs, Outputs, State, start, scan)

import Dict exposing (Dict)


type Tick
    = Tick Int


type alias Inputs =
    { delta : Int }


type alias Outputs =
    { tick : Tick
    , count : Int
    }


type alias State =
    { tick : Tick
    , counts : Dict String Int
    }


start : State
start =
    { tick = Tick 0
    , counts = Dict.fromList [ ( "a", 0 ) ]
    }


scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    let
        tick =
            case state.tick of
                Tick number -> Tick (number + inputs.delta)

        counts =
            Dict.update "a" (Maybe.map (\number -> number + 1)) state.counts
    in
    ( { tick = tick, counts = counts }, { tick = tick, count = Maybe.withDefault 0 (Dict.get "a" counts) } )
"""

[<Fact>]
let ``a state with a custom type and a Dict replays`` () =
    project customSource (fun folder ->
        let start = "{ counts = Dict.fromList [(\"a\",0)], tick = Tick 0 }"
        let scans = [
            at 1, "{ delta = 1 }", Some "{ count = 1, tick = Tick 1 }"
            at 2, "{ delta = 2 }", Some "{ count = 2, tick = Tick 3 }"
            at 3, "{ delta = 1 }", Some "{ count = 3, tick = Tick 4 }"
        ]
        let file = writeRecording folder start scans
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Equal("The logic decides the same in all 3 scans.\n", output)
        Assert.Equal("", errors))

[<Fact>]
let ``six thousand scans replay`` () =
    project tankSource (fun folder ->
        let file = writeRecording folder "{ filling = False, heating = False }" (goodScans 6000)
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Equal("The logic decides the same in all 6000 scans.\n", output)
        Assert.Equal("", errors))
