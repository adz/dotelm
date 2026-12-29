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


main : Settings -> Task String ()
main settings =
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
