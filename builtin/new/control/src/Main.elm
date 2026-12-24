module Main exposing (main)

import Control
import Plant
import Tank
import Task exposing (Task)


main : Task String ()
main =
    Control.run
        { every = 100
        , limit = 50
        , keep = 10 * 60 * 1000
        , read = Task.map2 inputs Plant.level Plant.temperature
        , scan = Tank.scan
        , write = write
        , safe = Tank.safe
        , down = \_ -> []
        , retry = 1000
        , start = Tank.start
        }


inputs : Int -> Int -> Tank.Inputs
inputs level temperature =
    { level = level, temperature = temperature, stopPressed = False }


write : Tank.Outputs -> Task String ()
write outputs =
    Plant.setHeater outputs.heater
        |> Task.andThen (\_ -> Plant.setInlet outputs.inlet)
