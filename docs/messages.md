# Reading and writing the messages of a protocol

Describe the messages of a protocol in a grammar, and `dotelm messages` writes an Elm module with a type, a reader and a
writer for each. The reader refuses what the grammar does not allow, and says where. The writer refuses a value that would
read back as another one.

## Write a grammar

This one, `modbus.messages`, describes one request of Modbus and what can answer it:

```text
grammar Modbus bigEndian

message ReadHoldingRegisters reply(Reply(count))
    function : u8 = 0x03
    address  : u16
    count    : u16 range(1..125)

message Reply input(count : u16)
    function : u8
    switch(function)
        0x03 Registers(count)
        0x83 Refused

message Registers input(count : u16)
    bytes  : u8 = count * 2
    values : u16 repeat(count)

message Refused
    reason : Reason

values Reason : u8
    1 IllegalFunction
    2 IllegalAddress
    else Other
```

Make the module, and make it again after each change of the grammar:

```bash
dotelm messages modbus.messages --out src
```

With `--check` it writes nothing, and exits with 1 when the module is not what the grammar makes.

## Use the module

The project needs `dotelm/messages` in its `elm.json`. The module has these types:

```text
type alias ReadHoldingRegisters =
    { address : Int, count : Int }

type Reply
    = ReplyRegisters Registers
    | ReplyRefused Refused

type alias Registers =
    { values : List Int }
```

A field with `=` is not in the type, as there is nothing to choose. A field that only counts a list is not there either.

| To | Write |
| --- | --- |
| Make the bytes of a request | `writeReadHoldingRegisters { address = 107, count = 3 }` |
| Read the reply to it, when all bytes are there | `Message.whole (readReplyToReadHoldingRegisters asked) bytes` |
| Read it while bytes are still arriving | `Message.arriving (readReplyToReadHoldingRegisters asked)` |
| Tell someone what is wrong | `Message.explain problem` |

`Message.arriving` gives what `Connection.receiveUntil` needs, so a connection can wait for a whole message.

A problem names the field and the byte: ``At byte 1, in `bytes`: 4 can't be there.``

## Put a frame around the messages

Many protocols put the same bytes around every message, with a length. Describe those once, as a frame:

```text
frame Tcp(Body)
    transaction : u16
    protocol    : u16 = 0
    length      : u16 range(2..254)
    unit        : u8
    body        : Body size(length - 1)
```

`Body` stands for whichever message is inside. In Elm the type is `Tcp body`, a record with
`transaction`, `unit` and `body`. The reader and the writer are given those of the message:

| To | Write |
| --- | --- |
| Write a request in its frame | `{ transaction = 1, unit = 17, body = asked } \|> writeTcp writeReadHoldingRegisters` |
| Read the reply in its frame | `readTcp (readReplyToReadHoldingRegisters asked)` |

The length is worked out. When reading, a message has to fill its size exactly.

A checksum is worked out too, by an Elm function from the bytes to a number. This is the frame of Modbus on a serial line:

```text
frame Serial(Body)
    unit : u8
    body : Body
    crc  : u16 littleEndian = Checksum.modbus(unit, body)
```

`Checksum.modbus` comes with `dotelm/messages`. A function of your own can stand there in the same way, such as `Sums.add(body)`
for `add : List Int -> Int` in your module `Sums`. Without a size, the message inside has to show by itself where it ends.

## The language

Each line in a message is `name : type`, and then what limits it.

| Word | Means |
| --- | --- |
| `u8`, `u16`, `u32` | A number from 0, of so many bits |
| `s8`, `s16`, `s32` | A number that may be negative |
| `Refused` | Another message, or named values |
| `= x` | It is exactly this. `x` may count with what is already known: `count * 2` |
| `= Checksum.modbus(unit, body)` | It is what this function gives for the bytes of the fields right before it |
| `range(1..125)`, `oneOf(0, 0xFF00)` | It is one of these |
| `repeat(count)` | So many of them |
| `size(length - 1)` | This message fills exactly so many bytes. Only single numbers can come before it |
| `untilEnd max(252)` | It goes on to the last byte, with at most so many. Without a size, use `Message.whole` |
| `switch(function)` | The number on the line before decides which message follows. Nothing else can be there |
| `else` | The branch for every other number, or the name for every other value |
| `input(count : u16)` | What a message has to be given by whoever names it |
| `reply(Reply(count))` | The message that answers this one |
| `bigEndian`, `littleEndian` | Which byte of a number comes first, for the grammar or one field |
| `-- ...` | A remark |

When several numbers lead to one message, or `else` does, the value in Elm keeps the number: `ItemRest 9 { ... }`.

`dotelm messages` refuses a grammar with a mistake that it can see: a number of two bytes without a byte order, a count that
is used before it is known, a message inside itself, or a field behind one that goes on to the end. It cannot see whether the
grammar is what a device really sends. Test it with bytes from the device or from the protocol's own document.
