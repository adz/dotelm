module Plc exposing (inputs, outputs)

{-| The addresses of the PLC, each written once beside its name.
-}

import Modbus
import Tank


level : Modbus.Input Int
level =
    Modbus.inputRegister "level" 0


temperature : Modbus.Input Int
temperature =
    Modbus.inputRegister "temperature" 1 |> Modbus.map Modbus.signed


stop : Modbus.Input Bool
stop =
    Modbus.input "stop button" 0


heater : Modbus.Output Bool
heater =
    Modbus.coil "heater" 0


inlet : Modbus.Output Bool
inlet =
    Modbus.coil "inlet" 1


{-| What the logic reads.
-}
inputs : Modbus.Input Tank.Inputs
inputs =
    Modbus.map3
        (\newLevel newTemperature isPressed ->
            { level = newLevel, temperature = newTemperature, stopPressed = isPressed }
        )
        level
        temperature
        stop


{-| What the logic writes.
-}
outputs : Tank.Outputs -> List Modbus.Setting
outputs wanted =
    [ heater |> Modbus.set wanted.heater
    , inlet |> Modbus.set wanted.inlet
    ]
