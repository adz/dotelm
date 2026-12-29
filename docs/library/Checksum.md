# Checksum

In the package dotelm/messages. To use it: `dotelm install dotelm/messages`

Numbers that show whether bytes arrived as they were sent. A grammar uses one with
`crc : u16 littleEndian = Checksum.modbus(unit, body)`, or a function of your own, from bytes to a number.

## arc

```elm
arc : List Int -> Int
```

The checksum CRC-16/ARC. It is that of Modbus with another start.

    arc [ 0x31, 0x43, 0x30, 0x37 ]
    --> 0xFEAA

## modbus

```elm
modbus : List Int -> Int
```

The checksum of Modbus on a serial line, CRC-16/MODBUS. It is sent with the lower byte first.

    modbus [ 0x11, 0x03, 0x00, 0x6B, 0x00, 0x03 ]
    --> 0x8776
