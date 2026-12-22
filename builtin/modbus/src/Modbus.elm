module Modbus exposing
    ( Device, device
    , readCoils, readInputs, readRegisters, readInputRegisters
    , writeCoils, writeRegisters
    , signed
    )

{-| Reads and writes equipment that speaks Modbus TCP: PLCs, I/O modules, drives and meters.

Addresses count from 0, as they travel. A manual that says 40001 means register 0, and 40011 register 10.

The connection is made when it is first needed and kept. After a failure the next call makes a new one. Calls to one
device take turns. A device that does not answer within 5 seconds is a failure.


# Devices

@docs Device, device


# Reading

@docs readCoils, readInputs, readRegisters, readInputRegisters


# Writing

@docs writeCoils, writeRegisters


# Numbers

@docs signed

-}

import Modbus.Wire as Wire
import Task exposing (Task)


type Device
    = Device String Int Int


{-| `device "192.168.1.10" 502 1` is unit 1 at that address. The port is nearly always 502. A device with an address of
its own usually takes any unit; behind a gateway the unit says which one is meant.
-}
device : String -> Int -> Int -> Device
device =
    Device


{-| Outputs that are on or off, as they are now: `readCoils plc address count`, at most 2000.
-}
readCoils : Device -> Int -> Int -> Task String (List Bool)
readCoils from address count =
    read 1 from address count |> Task.map (List.map isOn)


{-| Inputs that are on or off, such as switches: at most 2000.
-}
readInputs : Device -> Int -> Int -> Task String (List Bool)
readInputs from address count =
    read 2 from address count |> Task.map (List.map isOn)


{-| Holding registers, which can be written too: at most 125, each from 0 to 65535.
-}
readRegisters : Device -> Int -> Int -> Task String (List Int)
readRegisters =
    read 3


{-| Input registers, such as measurements: at most 125, each from 0 to 65535.
-}
readInputRegisters : Device -> Int -> Int -> Task String (List Int)
readInputRegisters =
    read 4


{-| Sets outputs from an address on, all in one request: at most 1968.
-}
writeCoils : Device -> Int -> List Bool -> Task String ()
writeCoils (Device host port_ unit) address values =
    Wire.write host port_ unit 15 address (List.map fromBool values)


{-| Sets holding registers from an address on, all in one request: at most 123, each from -32768 to 65535.
-}
writeRegisters : Device -> Int -> List Int -> Task String ()
writeRegisters (Device host port_ unit) address values =
    Wire.write host port_ unit 16 address values


{-| A register as a number that can be negative: `signed 65535` is -1.
-}
signed : Int -> Int
signed register =
    if register >= 32768 then
        register - 65536

    else
        register


read : Int -> Device -> Int -> Int -> Task String (List Int)
read function (Device host port_ unit) address count =
    Wire.read host port_ unit function address count


isOn : Int -> Bool
isOn bit =
    bit /= 0


fromBool : Bool -> Int
fromBool value =
    if value then
        1

    else
        0
