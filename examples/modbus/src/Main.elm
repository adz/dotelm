module Main exposing (main)

import Control
import Modbus
import Process
import Tank
import Task exposing (Task)


{-| Input registers 0 and 1 are the level and the temperature, input 0 is the stop button, and coils 0 and 1 are the
heater and the inlet valve.
-}
plc : Modbus.Device
plc =
    Modbus.device "127.0.0.1" 1502 1


main : Task String ()
main =
    Control.run
        { every = 100
        , limit = 50
        , keep = 10 * 60 * 1000
        , read = read
        , scan = Tank.scan
        , write = write
        , safe = Tank.safe
        , start = Tank.start
        }
        |> Task.onError (\_ -> Process.sleep 1000 |> Task.andThen (\_ -> main))


read : Task String Tank.Inputs
read =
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


write : Tank.Outputs -> Task String ()
write outputs =
    Modbus.writeCoils plc 0 [ outputs.heater, outputs.inlet ]
