module Main exposing (Settings, main)

import Control
import Modbus
import Plc
import Tank
import Task exposing (Task)


{-| Where the PLC is. The values are in settings.json.
-}
type alias Settings =
    { address : String
    , tcpPort : Int
    , unit : Int
    }


{-| A cycle like that of a PLC: every 100 ms, `Control.run` reads the inputs, lets `scan` calculate and writes the
outputs. When reading or writing fails, it makes the outputs safe and tries again.

What each line sets: [docs/control.md](../../../docs/control.md), under "Running it".

-}
main : Settings -> Task String ()
main settings =
    needs Connection, Control
    let
        plc =
            Modbus.device settings.address settings.tcpPort settings.unit
    in
    Control.run
        { every = 100
        , limit = 50
        , keep = 10 * 60 * 1000
        , read = Modbus.read plc Plc.inputs
        , scan = Tank.scan
        , write = Plc.outputs >> Modbus.write plc
        , safe = Tank.safe
        , down = \_ -> []
        , retry = 1000
        , start = Tank.start
        }
