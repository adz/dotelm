module Crc exposing (modbus)

import Bitwise


modbus : List Int -> Int
modbus bytes =
    bytes |> List.foldl (\byte crc -> Bitwise.xor crc byte |> shift 8) 0xFFFF


shift : Int -> Int -> Int
shift times crc =
    if times == 0 then
        crc

    else if Bitwise.and 1 crc == 1 then
        shift (times - 1) (Bitwise.xor 0xA001 (Bitwise.shiftRightZfBy 1 crc))

    else
        shift (times - 1) (Bitwise.shiftRightZfBy 1 crc)
