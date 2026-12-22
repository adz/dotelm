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
            Crc.modbus (List.take end bytes)
    in
    if end < 1 then
        Err { field = "crc", at = List.length bytes, found = "the end" }

    else if List.drop end bytes /= [ modBy 256 crc, crc // 256 ] then
        Err { field = "crc", at = end, found = "another checksum" }

    else
        Wire.read (Wire.map2 (\unit value -> { unit = unit, body = value }) (Wire.u8 "unit") body) (List.take end bytes)
