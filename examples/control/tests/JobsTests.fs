/// Loops with rates of their own and jobs beside them, and what goes between them.
[<Xunit.Collection "real time">]
module Example.Control.Tests.JobsTests

open System
open System.Threading
open Axial
open DotElm
open DotElm.Core
open Example.Control.Tests.ControlTests
open Xunit

let private program body =
    load (
        buildSources
            ("""module Main exposing (main)

import Control
import Jobs
import Plant
import Process
import Task exposing (Task)


loop : Int -> Task String level -> (level -> Task String ()) -> Task String ()
loop every read write =
    Control.run
        { every = every
        , limit = 50
        , keep = 0
        , read = Task.map Just read
        , scan = \level _ -> ( (), level )
        , write = Maybe.map write >> Maybe.withDefault (Task.succeed ())
        , safe = Nothing
        , down = \_ -> []
        , retry = 0
        , start = ()
        }


ignore : value -> Task x ()
ignore _ =
    Task.succeed ()


"""
             + body)
            "module Tank exposing (tank)\n\n\ntank : Int\ntank =\n    1\n"
    )

[<Fact>]
let ``two loops run at rates of their own, and one that fails stops the other`` () =
    let image =
        program
            """main : Task String ()
main =
    Jobs.together [ loop 10 Plant.level ignore, loop 100 Plant.temperature ignore ]
"""
    let temperatures = ref 0
    let asked count = Flow.sync (fun () -> temperatures.Value <- count)
    let plant = Pretend(read = (fun count -> if count = 1002 then Flow.fail "gone" else Flow.succeed ()), asked = asked)
    Assert.Equal(Some 1, run image simulated plant never)
    Assert.Equal(1002, plant.Reads)
    Assert.InRange(temperatures.Value, 100, 103)

[<Fact>]
let ``a job beside a loop shares its latest value, and its failure is its own when it is handled`` () =
    let image =
        program
            """main : Task String ()
main =
    Jobs.shared 0 |> Task.andThen together


together : Jobs.Shared Int -> Task String ()
together latest =
    Jobs.together
        [ loop 100 (Task.map2 (\_ now -> now) Plant.level (Jobs.get latest)) (\value -> Plant.setHeater (value == 3))
        , Plant.temperature
            |> Task.andThen (Jobs.set latest)
            |> Task.onError (\_ -> Task.succeed ())
            |> Jobs.repeat 1000
        ]
"""
    let plant =
        Pretend(
            read = (fun count -> if count = 50 then Flow.fail "the end" else Flow.succeed ()),
            asked = (fun count -> if count = 2 then Flow.fail "off" else slow 400),
            temperatureAt = int64
        )
    Assert.Equal(Some 1, run image simulated plant never)
    let on = plant.Log |> Seq.findIndex ((=) "heater True")
    // 400 ms, 1000 to the one that fails, 1000 to the third, which takes 400 again.
    Assert.InRange(on, 27, 31)

[<Fact>]
let ``readings go to a slow worker without holding up the loop, and what does not fit is counted`` () =
    let image =
        program
            """main : Task String ()
main =
    Jobs.queue 5 |> Task.andThen together


together : Jobs.Queue Int -> Task String ()
together readings =
    Jobs.together [ loop 100 Plant.level (\level -> Jobs.put readings level), publish readings ]


publish : Jobs.Queue Int -> Task String ()
publish readings =
    Jobs.take readings
        |> Task.andThen (\{ values, lost } -> Plant.setInlet (List.length values == 5 && lost >= 4))
        |> Task.andThen (\_ -> Process.sleep 1000)
        |> Task.andThen (\_ -> publish readings)
"""
    let fits = ref 0
    let plant =
        Pretend(
            read = (fun count -> if count = 60 then Flow.fail "the end" else Flow.succeed ()),
            inletSet = fun on -> if on then fits.Value <- fits.Value + 1
        )
    Assert.Equal(Some 1, run image simulated plant never)
    Assert.Equal(60, plant.Reads)
    // Ten readings a second, of which five fit.
    Assert.Equal(5, fits.Value)

[<Fact>]
let ``a time limit ends work that takes too long, and frees the connection it used`` () =
    let image =
        program
            """main : Task String ()
main =
    ask |> Task.onError (\error -> Plant.setHeater (error == "too slow")) |> Task.andThen (\_ -> ask)


ask : Task String ()
ask =
    Plant.temperature |> Jobs.timeout 500 "too slow" |> Task.andThen (\value -> Plant.setHeater (value /= 20))
"""
    let plant =
        Pretend(
            asked = (fun count -> slow (if count = 1 then 60_000 else 400)),
            temperatureAt = (fun _ -> 20L),
            oneLine = true
        )
    Assert.Equal(Some 0, run image simulated plant never)
    Assert.Equal<string list>([ "heater True"; "heater False" ], List.ofSeq plant.Log)

[<Fact>]
let ``work that fails in time keeps its own error`` () =
    let image =
        program
            """main : Task String ()
main =
    Plant.temperature
        |> Jobs.timeout 500 "too slow"
        |> Task.map (\_ -> ())
        |> Task.onError (\error -> Plant.setHeater (error == "off"))
"""
    let plant = Pretend(asked = (fun _ -> Flow.fail "off"))
    Assert.Equal(Some 0, run image simulated plant never)
    Assert.Equal<string list>([ "heater True" ], List.ofSeq plant.Log)

[<Fact>]
let ``a loop can ask and read answers inside a time limit and beside other work`` () =
    let image =
        program
            """main : Task String ()
main =
    Control.question |> Task.andThen control


control : Control.Question Int -> Task String ()
control meter =
    loop 100
        (Task.map2 Tuple.pair Plant.level (Control.answer meter) |> Jobs.timeout 40 "too slow")
        (\( level, answer ) ->
            Jobs.together
                [ Plant.setHeater (answer == Just (Ok 20))
                , if level == 1 then Control.ask meter Plant.temperature else Task.succeed ()
                ]
        )
"""
    let plant =
        Pretend(
            read = (fun count -> if count = 10 then Flow.fail "the end" else Flow.succeed ()),
            temperatureAt = (fun _ -> 20L),
            filled = -1L
        )
    Assert.Equal(Some 1, run image simulated plant never)
    Assert.Contains("heater True", plant.Log)
