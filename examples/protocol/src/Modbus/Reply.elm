module Modbus.Reply exposing (Reason(..), Reply(..), readReason, writeReason)

import Wire exposing (Reader)


type Reply answer
    = Answered answer
    | Refused Reason


type Reason
    = IllegalFunction
    | IllegalAddress
    | IllegalValue
    | DeviceFailed
    | DeviceBusy
    | Other Int


readReason : Reader Reason
readReason =
    Wire.u8 "reason"
        |> Wire.map
            (\code ->
                case code of
                    1 ->
                        IllegalFunction

                    2 ->
                        IllegalAddress

                    3 ->
                        IllegalValue

                    4 ->
                        DeviceFailed

                    6 ->
                        DeviceBusy

                    _ ->
                        Other code
            )


writeReason : Reason -> List Int
writeReason reason =
    Wire.write8
        (case reason of
            IllegalFunction ->
                1

            IllegalAddress ->
                2

            IllegalValue ->
                3

            DeviceFailed ->
                4

            DeviceBusy ->
                6

            Other code ->
                code
        )
