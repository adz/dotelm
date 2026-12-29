module Checksum exposing (arc, modbus)

{-| Numbers that show whether bytes arrived as they were sent. A grammar uses one with
`crc : u16 littleEndian = Checksum.modbus(unit, body)`, or a function of your own, from bytes to a number.

@docs arc, modbus

-}

import Bitwise


{-| The checksum CRC-16/ARC. It is that of Modbus with another start.

    arc [ 0x31, 0x43, 0x30, 0x37 ]
    --> 0xFEAA

-}
arc : List Int -> Int
arc =
    from 0


{-| The checksum of Modbus on a serial line, CRC-16/MODBUS. It is sent with the lower byte first.

    modbus [ 0x11, 0x03, 0x00, 0x6B, 0x00, 0x03 ]
    --> 0x8776

-}
modbus : List Int -> Int
modbus =
    from 0xFFFF


from : Int -> List Int -> Int
from start bytes =
    bytes |> List.foldl (\byte crc -> Bitwise.xor crc byte |> shift 8) start


shift : Int -> Int -> Int
shift times crc =
    if times == 0 then
        crc

    else if Bitwise.and 1 crc == 1 then
        shift (times - 1) (Bitwise.xor 0xA001 (Bitwise.shiftRightZfBy 1 crc))

    else
        shift (times - 1) (Bitwise.shiftRightZfBy 1 crc)
