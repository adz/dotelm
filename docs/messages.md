# Reading and writing the messages of a protocol

Describe the messages of a protocol in a grammar, and `dotelm messages` writes an Elm module with a type, a reader and a
writer for each. The reader refuses what the grammar does not allow, and says where. The writer refuses a value that
would read back as another one.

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

The module needs a package: `dotelm install dotelm/messages`. It has these types:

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

The reader in the module has a step for each field, in the order of the grammar:

```elm
readReadHoldingRegisters : Reader ReadHoldingRegisters
readReadHoldingRegisters =
    do
        _ <- Message.unsigned "function" 1 BigEndian |> Message.exactly "function" 3
        address <- Message.unsigned "address" 2 BigEndian
        count <- Message.unsigned "count" 2 BigEndian |> Message.range "count" 1 125
        Message.succeed { address = address, count = count }
```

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

A checksum is worked out too, by an Elm function from the bytes to a number. This is the frame of Modbus on a serial
line:

```text
frame Serial(Body)
    unit : u8
    body : Body
    crc  : u16 littleEndian = Checksum.modbus(unit, body)
```

`Checksum.modbus` comes with `dotelm/messages`. A function of your own can stand there in the same way, such as
`Sums.add(body)` for `add : List Int -> Int` in your module `Sums`. Without a size, the message inside has to show by
itself where it ends.

## Marks and escaping

Many devices put marks around a message in place of a length. This is the frame of a pump controller:

```text
frame Line(Body) starts(0x10, 0x02) ends(0x10, 0x03) max(255) escape(0x10)
    address : u8
    body    : Body
    crc     : u16 littleEndian = Checksum.arc(address, body)
```

A `10` inside, such as one in the checksum, could be taken for the start of the end mark. So the sender puts an escape
byte in front of it. That is what `escape` says, and the messages inside know nothing of it: the reader takes the
escape bytes out, and the writer puts them in.

| A device sends | For a byte inside | Write |
| --- | --- | --- |
| the byte twice | `10` becomes `10 10` | `escape(0x10)` |
| another byte in front | `7E` becomes `1B 7E`, and `1B` becomes `1B 1B` | `escape(0x7E, 0x1B) with(0x1B)` |
| another byte in front, and the byte changed | `7E` becomes `7D 5E`, and `7D` becomes `7D 5D` | `escape(0x7E, 0x7D) with(0x7D) xor(0x20)` |

- **`max` is needed,** as a sender that never ends its message would fill the memory. It counts what is between the
  marks, as it is sent.
- **A checksum is over the bytes before they are escaped,** and is escaped itself.
- **Without `escape`,** the first end mark ends the frame, and a message that has one inside can't be written.

## Numbers written as text

Some devices write the number 42 as the characters `0042`, or as `42;`:

```text
message Authorise
    code   : u8 = "A"
    nozzle : digits max(2) optional then(";")
    amount : digits max(8) range(1..500000) then(";")
    price  : digits(4)
```

`{ nozzle = Nothing, amount = 6000, price = 85 }` is written as `A;6000;0085`. In Elm all of them are an `Int`, or a
`Maybe Int` for one that is `optional`.

A text of one character stands for its number, so `"A"` is the same as `0x41`. That works wherever a number does, also in
a `switch` and in named values.

## The language

Each line in a message is `name : type`, and then what limits it.

| Word | Means |
| --- | --- |
| `u8`, `u16`, `u32` | A number from 0, of so many bits |
| `s8`, `s16`, `s32` | A number that may be negative |
| `digits(4)` | A number written as so many digits, with zeros in front |
| `digits max(8)` | A number of 1 to so many digits. It ends where no digit follows, so it needs a `then` |
| `Refused` | Another message, or named values |
| `= x` | It is exactly this. `x` may count with what is already known: `count * 2` |
| `= Checksum.modbus(unit, body)` | It is what this function gives for the bytes of the fields right before it |
| `range(1..125)`, `oneOf(0, 0xFF00)` | It is one of these |
| `then(";")` | These bytes always stand behind it. They are not in the type |
| `optional` | A number with `digits max(...)` may be missing. What `then` says still stands there |
| `repeat(count)` | So many of them |
| `size(length - 1)` | This message fills exactly so many bytes. Only single numbers can come before it |
| `untilEnd max(252)` | It goes on to the last byte, with at most so many. Without a size, use `Message.whole` |
| `switch(function)` | The number on the line before decides which message follows. Nothing else can be there |
| `else` | The branch for every other number, or the name for every other value |
| `input(count : u16)` | What a message has to be given by whoever names it |
| `reply(Reply(count))` | The message that answers this one |
| `starts(0x02)`, `ends(0x03) max(255)` | The marks around a frame, and how many bytes can be between them |
| `escape(0x10)`, `with(0x7D)`, `xor(0x20)` | Which bytes in a frame are escaped, with what, and how they are changed |
| `"A"`, `"\r\n"` | The numbers of these characters. More than one only fits in `then`, `starts` and `ends` |
| `bigEndian`, `littleEndian` | Which byte of a number comes first, for the grammar or one field |
| `-- ...` | A remark |

When several numbers lead to one message, or `else` does, the value in Elm keeps the number: `ItemRest 9 { ... }`.

`dotelm messages` refuses a grammar with a mistake that it can see: a number of two bytes without a byte order, a count
that is used before it is known, a message inside itself, or a field behind one that goes on to the end. It cannot see
whether the grammar is what a device really sends. Test it with bytes from the device or from the protocol's own
document.
