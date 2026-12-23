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

let private withFiles (files: (string * string) list) (action: string -> unit) =
    let folder = Directory.CreateTempSubdirectory("dotelm-replay-")
    try
        for relative, content in files do
            let path = Path.Combine(folder.FullName, relative)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, content)
        action folder.FullName
    finally
        folder.Delete true

let private helperProject body = [
    "elm.json", "{}"
    "src/Tank.elm",
    "module Tank exposing (Inputs, Outputs, State, safe, scan, start)\n\n"
    + "type alias Inputs =\n    { value : Int }\n\n"
    + "type alias Outputs =\n    { result : Int }\n\n"
    + "type alias State =\n    { count : Int }\n\n"
    + "start : State\nstart =\n    { count = 0 }\n\n"
    + "safe : Outputs\nsafe =\n    { result = 0 }\n\n"
    + "helper : Int -> Int\nhelper x =\n    requires x >= 0\n    ensures result == x + 1\n"
    + body
    + "\n\nscan : Inputs -> State -> ( State, Outputs )\nscan inputs state =\n"
    + "    ( { state | count = state.count + 1 }, { result = helper inputs.value } )\n"
]

[<Fact>]
let ``a broken requires and ensures on a helper stops replay`` () =
    let start = "{ count = 0 }"
    withFiles (helperProject "    x + 1") (fun folder ->
        let file = writeRecording folder start [ at 1, "{ value = 1 }", Some "{ result = 2 }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        let bad = writeRecording folder start [ at 1, "{ value = -1 }", Some "{ result = 0 }" ]
        let code, output, errors = invoke [ "replay"; bad; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Broken condition", output)
        Assert.Contains("Tank.helper", output)
        Assert.Contains("requires x >= 0", output)
        Assert.Contains("Scan 1", output))
    withFiles (helperProject "    x + 2") (fun folder ->
        let file = writeRecording folder "{ count = 0 }" [ at 1, "{ value = 1 }", Some "{ result = 2 }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Tank.helper", output)
        Assert.Contains("ensures result == x + 1", output)
        Assert.Contains("Result: 3", output))

let private guardSource =
    """module Guard exposing (Bounded, badList, fromBounds)

type Bounded
    = Bounded { low : Int, high : Int }
invariant (Bounded bounds) -> bounds.low < bounds.high

fromBounds : Int -> Int -> Bounded
fromBounds low high =
    if low < high then
        Bounded { low = low, high = high }
    else
        Bounded { low = 0, high = 1 }

badList : List Bounded
badList =
    [ Bounded { low = 5, high = 5 } ]
"""

let private guardTank =
    """module Tank exposing (Inputs, Outputs, State, safe, scan, start)

import Guard

type alias Inputs =
    { limit : Guard.Bounded }

type alias Outputs =
    { heater : Bool }

type alias State =
    { bound : Guard.Bounded }

start : State
start =
    { bound = Guard.fromBounds 0 10 }

safe : Outputs
safe =
    { heater = False }

scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ( state, safe )
"""

[<Fact>]
let ``an invariant of a type in another module is checked on inputs and state`` () =
    let files = [ "elm.json", "{}"; "src/Guard.elm", guardSource; "src/Tank.elm", guardTank ]
    let bad = "Maybe.withDefault (Guard.fromBounds 0 1) (List.head Guard.badList)"
    withFiles files (fun folder ->
        let file =
            writeRecording folder "{ bound = Guard.fromBounds 0 10 }" [
                at 1, $"{{ limit = {bad} }}", Some "{ heater = False }"
            ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("invariant (Bounded bounds) -> bounds.low < bounds.high", output)
        Assert.Contains("Guard.elm:", output)
        Assert.Contains("in Tank.scan", output)
        let file =
            writeRecording folder $"{{ bound = {bad} }}" [
                at 1, "{ limit = Guard.fromBounds 0 10 }", Some "{ heater = False }"
            ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("invariant (Bounded bounds) -> bounds.low < bounds.high", output)
        Assert.Contains("Guard.elm:", output))

[<Fact>]
let ``a requires broken by the logic input stops before the body runs`` () =
    let source =
        """module Tank exposing (Inputs, Outputs, State, safe, scan, start)

type alias Inputs =
    { level : Int }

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

scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    requires inputs.level >= 40
    if (if inputs.level == 20 then 9223372036854775807 + 1 else 0) == 0 then
        ( state, safe )
    else
        ( state, safe )
"""
    project source (fun folder ->
        let file = writeRecording folder "{ heating = False }" [ at 1, "{ level = 20 }", Some "{ heater = False }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("requires inputs.level >= 40", output)
        Assert.DoesNotContain("F001", output))

let private libraryElm =
    """{
    "type": "package",
    "name": "local/lib",
    "summary": "A rule in a library",
    "license": "BSD-3-Clause",
    "version": "1.0.0",
    "exposed-modules": [ "Lib" ],
    "elm-version": "0.19.0 <= v < 0.20.0",
    "dependencies": { "elm/core": "1.0.0 <= v < 2.0.0" },
    "test-dependencies": {}
}"""

let private libraryProjectElm =
    """{
    "type": "application",
    "source-directories": [ "src" ],
    "elm-version": "0.19.1",
    "dependencies": { "direct": { "elm/core": "1.0.5", "local/lib": "1.0.0" }, "indirect": {} },
    "test-dependencies": { "direct": {}, "indirect": {} }
}"""

let private libraryLib =
    """module Lib exposing (check)

check : Int -> Int
check n =
    ensures result == n
    if n == 99 then n + 1 else n
"""

let private libraryTank =
    """module Tank exposing (Inputs, Outputs, State, safe, scan, start)

import Lib

type alias Inputs =
    { n : Int }

type alias Outputs =
    { value : Int }

type alias State =
    { ready : Bool }

start : State
start =
    { ready = True }

safe : Outputs
safe =
    { value = 0 }

scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ( state, { value = Lib.check inputs.n } )
"""

[<Fact>]
let ``replay checks a rule in a library`` () =
    let files = [
        "project/elm.json", libraryProjectElm
        "project/dotelm.json", "{ \"libraries\": [ \"../lib\" ] }"
        "project/src/Tank.elm", libraryTank
        "lib/elm.json", libraryElm
        "lib/src/Lib.elm", libraryLib
    ]
    withFiles files (fun folder ->
        let projectFolder = Path.Combine(folder, "project")
        let file = writeRecording projectFolder "{ ready = True }" [ at 1, "{ n = 99 }", Some "{ value = 99 }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; projectFolder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Broken condition", output)
        Assert.Contains("Lib.check", output)
        Assert.Contains("ensures result == n", output)
        Assert.Contains("Result: 100", output))

[<Fact>]
let ``a watched self-tail-recursive function handles one hundred thousand steps`` () =
    let source =
        """module Tank exposing (Inputs, Outputs, State, safe, scan, start)

type alias Inputs =
    { steps : Int }

type alias Outputs =
    { total : Int }

type alias State =
    { done : Bool }

start : State
start =
    { done = False }

safe : Outputs
safe =
    { total = 0 }

count : Int -> Int
count n =
    ensures result >= 0
    if n <= 0 then 0 else count (n - 1)

scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ( state, { total = count inputs.steps } )
"""
    project source (fun folder ->
        let file = writeRecording folder "{ done = False }" [ at 1, "{ steps = 100000 }", Some "{ total = 0 }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 0), $"{code}: {output}{errors}")
        Assert.Contains("The logic decides the same in all 1 scans.", output))

let private curriedSource (ensuresLine: string) =
    """module Tank exposing (Inputs, Outputs, State, safe, scan, start)

type alias Inputs =
    { x : Int, y : Int }

type alias Outputs =
    { total : Int }

type alias State =
    { ready : Bool }

start : State
start =
    { ready = True }

safe : Outputs
safe =
    { total = 0 }

f : Int -> Int -> Int
f x =
    """
    + ensuresLine
    + """
    \y -> x + y

scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ( state, { total = f inputs.x inputs.y } )
"""

[<Fact>]
let ``a curried function with fewer parameters than arrows keeps its conditions`` () =
    let start = "{ ready = True }"
    let good = curriedSource "ensures result 0 == x"
    project good (fun folder ->
        let file = writeRecording folder start [ at 1, "{ x = 1, y = 2 }", Some "{ total = 3 }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 0), $"{code}: {output}{errors}"))
    let bad = curriedSource "ensures result 0 == x + 1"
    project bad (fun folder ->
        let file = writeRecording folder start [ at 1, "{ x = 1, y = 2 }", Some "{ total = 3 }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Tank.f", output)
        Assert.Contains("ensures result 0 == x + 1", output)
        Assert.Contains("Result: <function>", output))

let private aliasSource (ensuresLine: string) =
    """module Tank exposing (Inputs, Outputs, State, safe, scan, start)

type alias Inputs =
    { x : Int }

type alias Outputs =
    { total : Int }

type alias State =
    { ready : Bool }

start : State
start =
    { ready = True }

safe : Outputs
safe =
    { total = 0 }

g : Int -> Int
g x =
    x + 1

f : Int -> Int
f =
    """
    + ensuresLine
    + """
    g

scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ( state, { total = f inputs.x } )
"""

[<Fact>]
let ``a value alias with fewer parameters than arrows keeps its conditions`` () =
    let start = "{ ready = True }"
    let good = aliasSource "ensures result 5 == 6"
    project good (fun folder ->
        let file = writeRecording folder start [ at 1, "{ x = 2 }", Some "{ total = 3 }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 0), $"{code}: {output}{errors}"))
    let bad = aliasSource "ensures result 5 == 7"
    project bad (fun folder ->
        let file = writeRecording folder start [ at 1, "{ x = 2 }", Some "{ total = 3 }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("Tank.f", output)
        Assert.Contains("ensures result 5 == 7", output)
        Assert.Contains("Result: <function>", output))

[<Fact>]
let ``a value alias whose result type has an invariant is checked`` () =
    let tank =
        """module Tank exposing (Inputs, Outputs, State, safe, scan, start)

import Guard

type alias Inputs =
    { n : Int }

type alias Outputs =
    { ok : Bool }

type alias State =
    { ready : Bool }

start : State
start =
    { ready = True }

safe : Outputs
safe =
    { ok = True }

bad : Guard.Bounded
bad =
    Maybe.withDefault (Guard.fromBounds 0 1) (List.head Guard.badList)

f : Guard.Bounded
f =
    bad

scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ( state, { ok = f == Guard.fromBounds 0 1 } )
"""
    let files = [ "elm.json", "{}"; "src/Guard.elm", guardSource; "src/Tank.elm", tank ]
    withFiles files (fun folder ->
        let file = writeRecording folder "{ ready = True }" [ at 1, "{ n = 1 }", Some "{ ok = True }" ]
        let code, output, errors = invoke [ "replay"; file; "--project"; folder; "--logic"; "Tank.scan" ]
        Assert.True((code = 1), $"{code}: {output}{errors}")
        Assert.Contains("invariant (Bounded bounds) -> bounds.low < bounds.high", output)
        Assert.Contains("Guard.elm:", output))
