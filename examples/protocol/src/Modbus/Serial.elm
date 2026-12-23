module Modbus.Serial exposing (read, write)

import Crc
import Wire exposing (Problem, Reader)


write : Int -> List Int -> List Int
write unit body =
    let
        covered =
            Wire.write8 unit ++ body

        crc =
            Crc.modbus covered
    in
    covered ++ [ modBy 256 crc, crc // 256 ]


read : Reader body -> List Int -> Result Problem { unit : Int, body : body }
read body bytes =
    let
        end =
            List.length bytes - 2

        crc =
            bytes |> List.take end |> Crc.modbus
    in
    if end < 1 then
        Err { field = "crc", at = List.length bytes, found = "the end" }

    else if (bytes |> List.drop end) /= [ modBy 256 crc, crc // 256 ] then
        Err { field = "crc", at = end, found = "another checksum" }

    else
        bytes
            |> List.take end
            |> Wire.read (Wire.map2 (\unit value -> { unit = unit, body = value }) (Wire.u8 "unit") body)
