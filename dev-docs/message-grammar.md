# A grammar for messages

**Agreed on 24 December 2026, and built in part.** The library `Modbus` uses it.
[docs/messages.md](../docs/messages.md) has what works today: messages of whole bytes, with `switch`, `values`, `input`
and `reply`, frames with a length, a checksum, or marks and escaping, and numbers written as digits. Silence, other
text, bits, `peek`, `skip` and the byte order of a message are not there yet. Modbus is the first protocol. What the
grammar should give for one Modbus request is written by hand in [examples/protocol](../examples/protocol), with two
state machines, and that is tested and proved.

Programs that talk to devices and servers read and write messages, of bytes or of text. A grammar says what a message
looks like, close enough to the protocol's own document to be compared with it line by line.

## Three parts

| Part | Answers | Is |
| --- | --- | --- |
| Grammar | What do these bytes mean? | The language below |
| Conversation | What happens next? | An Elm function from an event and a state to a new state and actions |
| Driver | Who touches the network? | One piece of the runtime, the same for every protocol |

A grammar has no effects. The conversation acts when a whole message has arrived, time has run out or the connection was
closed. Its state says which grammar applies next, so a protocol can change its language halfway.

A grammar compiles to an Elm module with the types, a reader and a writer. The compiler, prover and tests that exist for
Elm then work for it too, and it needs no code generation of its own.

## The language

Each line is `name : type`, and then what limits it. A word that takes something is written `word(...)`, and so are calls
of Elm functions.

| Word | Means |
| --- | --- |
| `= x` | It is exactly this |
| `range(1..125)`, `oneOf(" -")` | It is one of these |
| `repeat(count)` | So many of them |
| `size(length - 1)` | It fills exactly so many bytes |
| `until("\r\n")`, `until(boundary)` | It goes on until this text, or what this field holds, and stops in front of it |
| `untilEnd` | It goes on to the end of what is around it |
| `untilComplete` | A frame ends as soon as its fields say that it is complete |
| `untilSilence(3.5bytes)`, `untilSilence(33bits)`, `untilSilence(4ms)`, `untilSilence(quiet)` | A frame ends when no byte has come for this time: what so many bytes or bits take on this line, or a fixed time |
| `switch(function)`, `else` | A field that is already known decides which message follows |
| `bigEndian`, `littleEndian`, `endian(wiring)` | Which byte of a number comes first, or which field says so |
| `skip : u8` | A line without a name: it is read past, and is not in the Elm type |
| `peek(u8)` | Looks without using it up |
| `input(count : u16)` | What a message has to be given: by the message that names it, or by the conversation |
| `reply(Registers(count))` | The message that answers this one, and what it is given |

Inside parentheses are only names and values of the grammar itself, and the words of the language are always outside. So a
field may have any name, such as `end`.

The types are `u8`, `u16` and so on by the number of bits, so also `u1` for a flag; `s16` for a number that may be negative;
`f32`; `char` and `text`. A message fills whole bytes. Codes with a meaning get names, and `else` keeps a number that is not
in the list, because devices send those:

```text
values Reason : u8
    1 IllegalFunction
    2 IllegalAddress
    3 IllegalValue
    4 DeviceFailed
    6 DeviceBusy
    else Other
```

A branch of a `switch` only names a message, and several values may share one. So the switch of a large protocol is its table
of contents, each message is short, and they can be in several files. A `switch` is a line like any other, with fields before
and after it. In Elm it is a custom type with a case for each branch; the field it is about is worked out from the case.

A length or count is said once. `values : u16 repeat(count)` is enough to read, and to work out `count` when writing.

## Modbus

```text
grammar Modbus bigEndian

-- The two frames. The messages inside are the same.

frame Tcp(Body)
    transaction : u16
    protocol    : u16 = 0
    length      : u16 range(2..254)
    unit        : u8
    body        : Body size(length - 1)

frame Serial(Body) untilComplete else untilSilence(3.5bytes)
    unit : u8
    body : Body max(253)
    crc  : u16 littleEndian = Crc.modbus(unit, body)

-- What can be asked, and what the answer to each looks like.

message Request
    function : u8
    switch(function)
        0x01 ReadCoils
        0x02 ReadInputs
        0x03 ReadHoldingRegisters
        0x04 ReadInputRegisters
        0x05 WriteCoil
        0x06 WriteRegister
        0x0F WriteCoils
        0x10 WriteRegisters

message Reply input(asked : Request)
    function : u8
    switch(function)
        asked.function        asked.reply
        asked.function + 0x80 Refused
        else                  Unexpected

-- Reading

message ReadCoils reply(Bits(count))
    address : u16
    count   : u16 range(1..2000)

message ReadInputs reply(Bits(count))
    address : u16
    count   : u16 range(1..2000)

message ReadHoldingRegisters reply(Registers(count))
    address : u16
    count   : u16 range(1..125)

message ReadInputRegisters reply(Registers(count))
    address : u16
    count   : u16 range(1..125)

message Bits input(count : u16)
    bytes  : u8 = (count + 7) / 8
    packed : u8 repeat(bytes)              -- eight coils in a byte, the lowest bit first

message Registers input(count : u16)
    bytes  : u8 = count * 2
    values : u16 repeat(count)

-- Writing

message WriteCoil reply(SameCoil(address, value))
    address : u16
    value   : u16 oneOf(0x0000, 0xFF00)    -- off, on

message WriteRegister reply(SameRegister(address, value))
    address : u16
    value   : u16

message WriteCoils reply(Written(address, count))
    address : u16
    count   : u16 range(1..1968)
    bytes   : u8 = (count + 7) / 8
    packed  : u8 repeat(bytes)

message WriteRegisters reply(Written(address, count))
    address : u16
    count   : u16 range(1..123)
    bytes   : u8 = count * 2
    values  : u16 repeat(count)

message SameCoil input(sentAddress : u16, sentValue : u16)
    address : u16 = sentAddress
    value   : u16 = sentValue

message SameRegister input(sentAddress : u16, sentValue : u16)
    address : u16 = sentAddress
    value   : u16 = sentValue

message Written input(sentAddress : u16, sentCount : u16)
    address : u16 = sentAddress
    count   : u16 = sentCount

-- When it goes wrong

message Refused
    reason : Reason

message Unexpected
    rest : u8 untilEnd max(252)
```

`asked.reply` is the message that the request names as its reply. A request says what it passes on, and the reply says
what it needs, with a type, as a call and a function do. So two requests can share one reply.

`Request` is a message of this grammar, and so also a type of the Elm module made from it. `input(asked : Request)` makes the
reader of a reply a function of one. The conversation keeps what it sent, and gives it:

```elm
type State
    = Idle
    | Waiting Modbus.Request

expects : State -> Maybe (Reader Modbus.Reply)
expects state =
    case state of
        Idle ->
            Nothing

        Waiting asked ->
            Just (Modbus.reply asked)
```

### The serial line

It has the same messages in another frame, without a length. What ends a frame is always written down, with its numbers.
Nothing about it is left to the driver:

- `untilComplete`: the fields say so themselves. We asked for three registers, so we know how long the answer is.
- `else untilSilence(3.5bytes)`: for a message that does not say it, such as `Unexpected`, or that stopped halfway. After
  a bad message, everything up to the next silence is dropped.

That is the time in which 3.5 bytes could be sent, as in the specification: 4 ms at 9600 baud, and less on a faster line. A
USB adapter can hold bytes back for longer, so a program can choose. The frame then takes the time as an input:
`frame Serial(Body) input(quiet : Time) untilComplete else untilSilence(quiet)`.

What it showed:

- `untilComplete` and `untilSilence` are new words, and so are times. Serial protocols count silence in the time that data
  takes: Modbus in bytes, PROFIBUS and BACnet MS/TP in bits. A byte on the line is more than 8 bits, because it has a start
  bit, a stop bit and perhaps a parity bit. So the settings of the line decide how long `3.5bytes` is.
- Silence alone is a poor end. A computer that is busy, or a USB adapter, makes a pause inside a message, and one message
  becomes two.
- `untilEnd` is followed by `crc`. It has to mean the end of the frame less what still follows, which the checker can
  work out only when that has a fixed size, and must refuse otherwise.
- A checksum is over bytes, not over values. `Crc.modbus` gets the bytes that `unit` and `body` were read from.

### Marks and escaping

A look at how about forty devices really send their messages settled the words:

- Three of them escape, each in its own way: the byte twice, another byte in front of it, and another in front with the
  byte changed. All are one form: which bytes, what stands in front, and what changes them. So there is no table of pairs.
- The end mark is told from what is inside by its first byte, which has to be escaped. The checker refuses marks where a
  reader could not tell, and an escape byte that is not escaped itself.
- One device works its checksum out over the escaped bytes. The grammar can't say that. `Checksum...` is always over the
  bytes as they mean.
- `then(";")` is for a mark that is always there. `until(...)` is for text that goes on up to a mark, and is not built.
- What only one device does is left out: a checksum that avoids some values, and a digit in the place of a mark.
- Checksums written as text are common, in eight of them. They are not built.

## MIDI

```text
message Event input(last : Status)
    first : peek(u8)
    switch(first)
        0x80..0xEF Fresh
        0x00..0x7F Running(last)

message Fresh
    status : Status
    data   : u8 repeat(status.dataLength)

message Running input(last : Status)
    data : u8 repeat(last.dataLength)
```

- 0xF0 to 0xFF is not covered, and the checker says so: system messages are missing here.

## SMTP

What the server says. A reply has one or more lines, and `-` after the code says that another follows. The conversation
collects them.

```text
message ReplyLine
    code : digit repeat(3)
    mark : char oneOf(" -")
    text : char until("\r\n") max(507)
    skip : text = "\r\n"
```

What the client says, in part:

```text
message Command
    verb : text until("\r\n", " ") max(12) anyCase
    switch(verb)
        "HELO" Hello
        "MAIL" From
        "DATA" Data
        else   Unknown

message Hello
    skip   : text = " "
    domain : char until("\r\n") max(255)
    skip   : text = "\r\n"

message From
    skip   : text = " FROM:<"
    sender : char until(">") max(254)
    skip   : text until("\r\n") max(200)
    skip   : text = "\r\n"

message Data
    skip : text = "\r\n"

message Unknown
    rest : char until("\r\n") max(507)
    skip : text = "\r\n"
```

The text of a mail. A line with only `.` ends it, so a line that begins with `.` is sent with one more.

```text
message MailLine
    first : peek(char)
    switch(first)
        "."  Dotted
        else Plain

message Dotted
    skip : char = "."
    rest : char until("\r\n") max(998)
    skip : text = "\r\n"

message Plain
    text : char until("\r\n") max(998)
    skip : text = "\r\n"
```

What it showed:

- `max(...)` is a new word, and not a choice: without it a sender that never ends its line fills the memory. The checker asks for
  it at every `until` that is not already inside a `size`.
- `anyCase` is a new word, because `MAIL` and `mail` are the same command.
- Writing `Plain` with a text that begins with `.` gives a line that reads back as `Dotted`. The checker has to find this,
  and the writer has to refuse it. A mail with such a line is otherwise cut short, or lets its author give commands.
- `Dotted` with an empty `rest` is the end of the mail. That is a decision, so it is the conversation's.
- The space and the line break have no meaning of their own. `skip` keeps them out of the Elm type.
- `verb` must stop before the space and leave it. So `until` never uses up what it stops at, and the next line reads it.
- The mark may also occur in the data. Reading would then stop too soon, so writing such a value is refused.

## Not tried yet

- A field that decides what the fields before it mean: `kind : peek(u8) at(3)`, three bytes further on. Every branch then
  needs that field in that place, or what is written reads back as something else.
- The order of bits, which messages on a CAN bus need.
- The order of a number of 64 bits in four registers.
- A message inside itself, such as a list in a list.

## What is checked

- No two branches fit the same input, and every other input has an answer.
- A length or count is known before it is used, and nothing is read past the end.
- Whatever is written reads back as the same value. What would not is refused.
- Every error names the field and the byte.
- Reading ends, and holds no more than a known number of bytes.
- Every field can be reached.
- `Other 2` would read back as `IllegalAddress`, so writing it is refused.
- After `untilEnd` only fields of a known size follow.

Whether the grammar is the right one shows only on recorded messages. A project keeps two folders of them, which must be read
and which must be refused, and the tool says which lines of the grammar none of them used.

## Byte order

`bigEndian`, `littleEndian` and `endian(...)` can stand on the grammar, a message, a branch or a field. The nearest one holds,
also for the messages inside. Without any, a number of more than one byte is refused: a forgotten byte order gives wrong
numbers and no error.

The message may decide it, as in a TIFF file:

```text
message Tiff
    mark : char repeat(2)
    switch(mark)
        "II" Body littleEndian
        "MM" Body bigEndian
```

Or the device does. Modbus has no numbers of 32 bits, so makers put them in two registers, each in their own way:

```text
message Temperature input(wiring : Endian)
    value : f32 endian(wiring)
```

| `Endian` | Bytes on the line |
| --- | --- |
| `BigEndian` | A B C D |
| `LittleEndian` | D C B A |
| `BigEndianSwapped` | B A D C |
| `LittleEndianSwapped` | C D A B |

The order has to be known before the first number that needs it. Whether it is the right one for a device cannot be checked.
A tool could show one known value in all four.

## Questions and their replies

A request names its reply, so that one can never be taken for another:

```text
message ReadHoldingRegisters reply(Registers(count))
```

The reply need not come next. A device may have to wait, or read something else first. So an incoming request gives the
conversation a `Question Registers`, a value that its state has to carry through as many states as it takes:

```elm
type State
    = Idle
    | Settling (Question Registers) ReadHoldingRegisters
    | ReadingSensor (Question Registers) Int
```

Every question ends once, and never by accident. A reply is one way for it to end:

| End | By | What is sent |
| --- | --- | --- |
| `answer question reply` | The program | The reply |
| `letGo question reason` | The program, for example when time is up | Nothing; the reason is logged |
| `Gone question`, an event | The other side, which closed the connection | Nothing |
| Restart | State and connections end together | Nothing; the other side sees the connection close |

| Mistake | Found by |
| --- | --- |
| A reply that nobody asked for, or of another kind | The types |
| A state that has forgotten who asked | The types: it cannot be made without the question |
| A question that disappears without a decision, or ends twice | A rule: after each step, every question that was open is in the state or has ended, and only once |
| Waiting for ever | Every wait has a limit |

Elm's types cannot say the third, because a value may be used twice or not at all. The compiler knows which states hold a
`Question`, so it can write that rule itself. In [examples/protocol](../examples/protocol) it is written by hand and proved.

The side that asks is the same the other way round: its state holds what it asked until the reply comes or time is up. A
reply that comes later must not be taken for the answer to the next question, and that is for the driver to prevent:

- Where messages have a number, as in Modbus TCP, it drops a reply with an old one. **Open:** the grammar has to say which
  field that is.
- Where they have none, as on a serial line, it waits and drops what comes before it asks again.

## Devices that get it wrong

A grammar describes what a device really sends. Each deviation is written once, with its reason, and the rest stays strict.

| A device | What to write |
| --- | --- |
| differs in a few places | A variation, with only what differs: `grammar AcmeMeter from(Modbus)` |
| fills in a field wrongly that nobody needs | `skip : u8` in place of the field |
| needs a pause, or takes fewer registers at a time | Nothing in the grammar: settings for the state machine |
| is hopeless in one message | A reader by hand in Elm for that message: `message Registers = AcmeMeter.registers(asked)` |

A field may be skipped only when nothing depends on it. A length that is the only way to find the end of a message may not.

A variation gives the same Elm types, so one state machine works with all of them, and a setting for each device chooses. A
reader by hand is listed as taken on trust. A proof says nothing about the device, but it holds whatever the device sends:
rubbish, silence and a broken connection are events like others.

What a new device does is found by recording it. The recording stays as a test, and a tool could try it on every variation.

## When a message cannot be read

An error says what was being read, and not only which byte was wrong: "I was reading the reply from device 3. It says that
4 bytes of data follow, but only 2 arrived."

- Every part has a name for people, such as "the temperature".
- After the parts that decide which message it is, no other message is tried, so the error is about that one.
- The tool lists every place where reading can fail, with an example of each, and says which have no message of their own.
  [Menhir](https://gallium.inria.fr/~fpottier/menhir/) does this for programming languages. The examples become tests.

Common mistakes with advice of their own, and going on after an error at a marked place, are for text that people write.
They come with text commands, such as those of laboratory instruments.

## Text, and languages

Binary messages with fixed limits come first, then commands of one line. Parts inside parts to any depth come only when a
device or a file needs them, but nothing in the description may rule them out. A whole language such as Elm is not a goal:
its layout rules, comments and advice need a parser written by hand.

## What exists

| | Reads and writes | State machine | Proofs |
| --- | --- | --- | --- |
| [RecordFlux](https://docs.adacore.com/live/wave/recordflux/html/recordflux_ug/20-overview.html) (SPARK) | Yes | In a language of its own | Yes |
| [EverParse 3D](https://project-everest.github.io/everparse/3d.html) (C) | Mostly checks input | No | Yes |
| [Spicy](https://docs.zeek.org/projects/spicy) (C++) | Reads | Code in hooks inside the grammar | No |
| [Kaitai Struct](https://doc.kaitai.io/serialization.html) (many) | Writes only in Java and Python | No | No |

RecordFlux is nearest. Named values, sizes in bits, the two folders of recorded messages and the check that every field can
be reached come from it. Its code is proved, where here only the state machines are. It has one byte order for a message, no
text up to a mark, no negative numbers and no time limits, and its state machines are a second language beside Elm.

## What comes next

The driver and the first part of the grammar are there: `Connection.Kept` keeps a connection for any protocol, and the
library `Modbus` gets its messages from a grammar.

1. Silence on a serial line, then checksums written as text, `until`, bits and numbers of floating point.
2. After that Axial: the same grammar makes F# types with a reader and a writer, and a `Connection` of `Axial.Network`
   then receives and sends whole messages. So reading and checking a grammar must not know about Elm; only the part that
   writes the code differs. Axial gets no framing functions of its own meanwhile.
