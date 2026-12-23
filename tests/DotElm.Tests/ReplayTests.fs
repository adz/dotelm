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

let private recordingLines start scans =
    "{\"recording\":1,\"ended\":\"fault\",\"start\":" + quoted start + "}"
    :: [ for time, inputs, outputs in scans -> scanLine time inputs outputs ]

let private writeRecording folder start (scans: (string * string * string option) list) =
    let path = Path.Combine(folder, "test.recording.jsonl")
    File.WriteAllLines(path, recordingLines start scans)
    path

let private writeKept folder logic name start scans =
    let place = Path.Combine(folder, "tests", "recordings", logic)
    Directory.CreateDirectory place |> ignore
    let path = Path.Combine(place, name + ".jsonl")
    File.WriteAllLines(path, recordingLines start scans)
    path

let private tankStart = "{ filling = False, heating = False }"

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

[<Fact>]
let ``a broken ensures condition stops replay before a different decision`` () =
    let broken =
        tankSource
            .Replace("inputs.temperature < 60", "inputs.temperature < 22")
            .Replace("inputs.level < 60 ||", "inputs.level < 50 ||")
    project broken (fun folder ->
        let scans = [ at 1, tankInputs 55 27 "False", Some(tankOutputs "True" "True") ]
        let file = writeRecording folder tankStart scans
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("not (Tuple.second result).heater || inputs.temperature < 22", output)
        Assert.Contains("src/Tank.elm:", output)
        Assert.Contains("Scan 1 at 2026-01-01T00:00:01.000Z", output)
        Assert.Contains("State before: { filling = False, heating = False }", output)
        Assert.Contains("Inputs: { level = 55, stopPressed = False, temperature = 27 }", output)
        Assert.Contains("Result: ", output)
        Assert.DoesNotContain("differs.", output)
        Assert.Equal("", errors))

[<Fact>]
let ``a broken requires condition is replayed before the decision`` () =
    let required =
        tankSource.Replace(
            "    ensures not (Tuple.second result).heater || inputs.level >= 30",
            "    requires inputs.level >= 40\n    ensures not (Tuple.second result).heater || inputs.level >= 30"
        )
    project required (fun folder ->
        let scans = [ at 1, tankInputs 35 50 "False", Some(tankOutputs "True" "True") ]
        let file = writeRecording folder tankStart scans
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("requires inputs.level >= 40", output)
        Assert.Contains("src/Tank.elm:", output)
        Assert.Contains("Scan 1", output)
        Assert.Contains("Result: ", output)
        Assert.Equal("", errors))

let private invariantSource =
    """module Tank exposing (Inputs, Outputs, State, start, scan)


type State
    = Level Int


invariant (Level amount) -> amount >= 0


type alias Inputs =
    { change : Int }


type alias Outputs =
    { amount : Int }


start : State
start =
    Level 0


scan : Inputs -> State -> ( State, Outputs )
scan inputs (Level amount) =
    let
        next =
            amount + inputs.change
    in
    ( Level next, { amount = next } )
"""

[<Fact>]
let ``an invariant of the state type is checked at each scan`` () =
    project invariantSource (fun folder ->
        let scans = [ at 1, "{ change = 1 }", Some "{ amount = 1 }"; at 2, "{ change = -5 }", Some "{ amount = -4 }" ]
        let file = writeRecording folder "Level 0" scans
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("invariant (Level amount) -> amount >= 0", output)
        Assert.Contains("src/Tank.elm:", output)
        Assert.Contains("Scan 2", output)
        Assert.Contains("State before: Level 1", output)
        Assert.Contains("Inputs: { change = -5 }", output)
        Assert.Contains("Result: ", output)
        Assert.Contains("Level -4", output)
        Assert.Equal("", errors))

[<Fact>]
let ``a module that does not compile shows its name and its errors`` () =
    let broken =
        tankSource.Replace(
            "safe : Outputs\nsafe =\n    { heater = False, inlet = False }",
            "safe : Outputs\nsafe =\n    1"
        )
    project broken (fun folder ->
        let file = writeRecording folder tankStart (goodScans 1)
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.Equal(2, code)
        let text = output + errors
        Assert.Contains("Tank", text)
        Assert.Contains("src/Tank.elm:", text)
        Assert.Contains("expected", text)
        Assert.DoesNotContain("The module has errors; correct them first.", text))

[<Fact>]
let ``check repeats a kept recording and its failure names approve`` () =
    let changed = tankSource.Replace("inputs.level < 60 ||", "inputs.level < 50 ||")
    project changed (fun folder ->
        writeKept folder "Tank.scan" "tank" tankStart [
            at 1, tankInputs 55 50 "False", Some(tankOutputs "True" "True")
        ]
        |> ignore
        let code, output, errors = invoke [ "check"; "--project"; folder ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Scan 1 at 2026-01-01T00:00:01.000Z differs.", output)
        Assert.Contains("then: { heater = True, inlet = True }", output)
        Assert.Contains("now: { heater = True, inlet = False }", output)
        Assert.Contains("Tank.scan/tank", output)
        Assert.Contains("dotelm approve", output))

[<Fact>]
let ``a kept recording that decides the same passes check`` () =
    project tankSource (fun folder ->
        writeKept folder "Tank.scan" "tank" tankStart (goodScans 2) |> ignore
        let code, output, errors = invoke [ "check"; "--project"; folder ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Contains("1 test passed", output))

[<Fact>]
let ``approve writes the new outputs for a kept recording`` () =
    let changed = tankSource.Replace("inputs.level < 60 ||", "inputs.level < 50 ||")
    project changed (fun folder ->
        let path =
            writeKept folder "Tank.scan" "tank" tankStart [
                at 1, tankInputs 55 50 "False", Some(tankOutputs "True" "True")
            ]
        let code, _, _ = invoke [ "check"; "--project"; folder ]
        Assert.Equal(1, code)
        let code, output, errors = invoke [ "approve"; "--project"; folder ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Contains("changed tests/recordings/Tank.scan/tank.jsonl", output)
        let lines = File.ReadAllLines path
        let scan = JsonDocument.Parse(lines[1]).RootElement
        Assert.Equal("{ heater = True, inlet = False }", scan.GetProperty("outputs").GetString())
        let code, output, errors = invoke [ "check"; "--project"; folder ]
        Assert.True((code = 0), $"{code}: {output}{errors}"))

[<Fact>]
let ``approve never writes a broken rule or a fault`` () =
    let broken =
        tankSource
            .Replace("inputs.temperature < 60", "inputs.temperature < 22")
            .Replace("inputs.level < 60 ||", "inputs.level < 50 ||")
    project broken (fun folder ->
        let path =
            writeKept folder "Tank.scan" "tank" tankStart [
                at 1, tankInputs 55 27 "False", Some(tankOutputs "True" "True")
            ]
        let before = File.ReadAllText path
        let code, _, _ = invoke [ "approve"; "--project"; folder ]
        Assert.NotEqual(0, code)
        Assert.Equal(before, File.ReadAllText path))
    let faulty =
        tankSource.Replace(
            "if inputs.stopPressed then",
            "if (if inputs.level == 99 then 9223372036854775807 + 1 else 0) == 0 && inputs.stopPressed then"
        )
    project faulty (fun folder ->
        let path =
            writeKept folder "Tank.scan" "tank" tankStart [
                at 1, tankInputs 99 50 "False", Some(tankOutputs "True" "False")
            ]
        let before = File.ReadAllText path
        let code, _, _ = invoke [ "approve"; "--project"; folder ]
        Assert.NotEqual(0, code)
        Assert.Equal(before, File.ReadAllText path))

let private threeArgumentSource =
    """module Tank exposing (Inputs, Outputs, Settings, State, safe, scan, start)

type alias Settings =
    { margin : Int }

type alias Inputs =
    { temperature : Int }

type alias Outputs =
    { heater : Bool }

type alias State =
    { heating : Bool }

start : State
start =
    { heating = False }

safe : Outputs
safe =
    { heater = False }

scan : Settings -> Inputs -> State -> ( State, Outputs )
scan settings inputs state =
    ( state, { heater = inputs.temperature < settings.margin } )
"""

[<Fact>]
let ``a logic with three arguments whose first is a record is sent the way out`` () =
    project threeArgumentSource (fun folder ->
        let scans = [ at 1, "{ temperature = 15 }", Some "{ heater = True }" ]
        let file = writeRecording folder "{ heating = False }" scans
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.Equal(2, code)
        Assert.Contains("inputs.settings", output + errors)
        Assert.Contains("inputs -> state -> ( state, outputs )", output + errors)
        Assert.DoesNotContain("Exception", output + errors))
