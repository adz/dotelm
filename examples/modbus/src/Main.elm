module Main exposing (Settings, main)

import Control
import Modbus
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
        , read = read plc
        , scan = Tank.scan
        , write = write plc
        , safe = Tank.safe
        , down = \_ -> []
        , retry = 1000
        , start = Tank.start
        }


{-| Input registers 0 and 1 are the level and the temperature, and input 0 is the stop button.
-}
read : Modbus.Device -> Task String Tank.Inputs
read plc =
    Task.map2 Tuple.pair (Modbus.readInputRegisters plc 0 2) (Modbus.readInputs plc 0 1)
        |> Task.andThen
            (\values ->
                case values of
                    ( [ level, temperature ], [ stopPressed ] ) ->
                        Task.succeed
                            { level = level, temperature = Modbus.signed temperature, stopPressed = stopPressed }

                    _ ->
                        Task.fail "The PLC gave another number of values."
            )


{-| Coils 0 and 1 are the heater and the inlet valve.
-}
write : Modbus.Device -> Tank.Outputs -> Task String ()
write plc outputs =
    Modbus.writeCoils plc 0 [ outputs.heater, outputs.inlet ]
