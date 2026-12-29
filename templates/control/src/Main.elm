module Main exposing (main)

import Control
import Plant
import Tank
import Task exposing (Task)


{-| A cycle like that of a PLC: every 100 ms, `Control.run` reads the inputs, lets `scan` calculate and writes the
outputs. When reading or writing fails, it makes the outputs safe and tries again.

What each line sets: [docs/control.md](../docs/control.md), under "Running it".

-}
main : Task String ()
main =
    needs Control, Plant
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
    do
        Plant.setHeater outputs.heater
        Plant.setInlet outputs.inlet
