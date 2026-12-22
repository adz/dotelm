# A grammar for messages

**Open:** a design on paper. Nothing of it is built. What the grammar should give for one Modbus request is written by hand in
[examples/protocol](../examples/protocol), with two state machines, and that is tested and proved.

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
| `until(crlf)`, `until(end)` | It goes on until this |
| `switch(function)`, `else` | A field that is already known decides which message follows |
| `order(big)`, `order(little)` | Which byte of a number comes first |
| `skip : u8` | A line without a name: it is read past, and is not in the Elm type |
| `peek(u8)` | Looks without using it up |
| `input(asked : Request)` | Something known outside: to the message around it, or to the conversation |

A branch of a `switch` only names a message, and several values may share one. So the switch of a large protocol is its table
of contents, each message is short, and they can be in several files. A `switch` is a line like any other, with fields before
and after it. In Elm it is a custom type with a case for each branch; the field it is about is worked out from the case.

A length or count is said once. `values : u16 repeat(count)` is enough to read, and to work out `count` when writing.

## Modbus

```text
grammar Modbus order(big)

-- The two frames. The messages inside are the same.

frame Tcp(Body)
    transaction : u16
    protocol    : u16 = 0
    length      : u16 range(2..254)
    unit        : u8
    body        : Body size(length - 1)

frame Serial(Body) ends(silence)
    unit : u8
    body : Body until(end) max(253)
    crc  : u16 order(little) = Crc.modbus(unit, body)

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

message ReadCoils reply(Bits)
    address : u16
    count   : u16 range(1..2000)

message ReadInputs reply(Bits)
    address : u16
    count   : u16 range(1..2000)

message ReadHoldingRegisters reply(Registers)
    address : u16
    count   : u16 range(1..125)

message ReadInputRegisters reply(Registers)
    address : u16
    count   : u16 range(1..125)

message Bits input(asked)
    bytes  : u8 = (asked.count + 7) / 8
    packed : u8 repeat(bytes)              -- eight coils in a byte, the lowest bit first

message Registers input(asked)
    bytes  : u8 = asked.count * 2
    values : u16 repeat(asked.count)

-- Writing

message WriteCoil reply(SameCoil)
    address : u16
    value   : u16 oneOf(0x0000, 0xFF00)    -- off, on

message WriteRegister reply(SameRegister)
    address : u16
    value   : u16

message WriteCoils reply(Written)
    address : u16
    count   : u16 range(1..1968)
    bytes   : u8 = (count + 7) / 8
    packed  : u8 repeat(bytes)

message WriteRegisters reply(Written)
    address : u16
    count   : u16 range(1..123)
    bytes   : u8 = count * 2
    values  : u16 repeat(count)

message SameCoil input(asked)
    address : u16 = asked.address
    value   : u16 = asked.value

message SameRegister input(asked)
    address : u16 = asked.address
    value   : u16 = asked.value

message Written input(asked)
    address : u16 = asked.address
    count   : u16 = asked.count

-- When it goes wrong

message Refused
    reason : u8    -- 1 function, 2 address, 3 value not allowed; 4 device failed

message Unexpected
    rest : u8 until(end) max(252)
```

`asked.reply` is the message that the request names as its reply.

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

It has the same messages in another frame, without a length: a frame ends when the line is silent for a while.

What it showed:

- `ends(silence)` is a new word. How long the silence is depends on the speed of the line, so the driver decides that.
- `until(end)` is followed by `crc`. It has to mean the end of the frame less what still follows, which the checker can
  work out only when that has a fixed size, and must refuse otherwise.
- A checksum is over bytes, not over values. `Crc.modbus` gets the bytes that `unit` and `body` were read from.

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
    text : char until(crlf) max(507)
```

What the client says, in part:

```text
message Command
    verb : text until(crlf, " ") max(12) anyCase
    switch(verb)
        "HELO" Hello
        "MAIL" From
        "DATA" Data
        else   Unknown

message Hello
    gap    : char = " "
    domain : char until(crlf) max(255)

message From
    gap    : text = " FROM:<"
    sender : char until(">") max(254)
    end    : text until(crlf) max(200)

message Data
    end : text = crlf

message Unknown
    rest : char until(crlf) max(507)
```

The text of a mail. A line with only `.` ends it, so a line that begins with `.` is sent with one more.

```text
message MailLine
    first : peek(char)
    switch(first)
        "."  Dotted
        else Plain

message Dotted
    dot  : char = "."
    rest : char until(crlf) max(998)

message Plain
    text : char until(crlf) max(998)
```

What it showed:

- `max(...)` is a new word, and not a choice: without it a sender that never ends its line fills the memory. The checker asks for
  it at every `until` that is not already inside a `size`.
- `anyCase` is a new word, because `MAIL` and `mail` are the same command.
- Writing `Plain` with a text that begins with `.` gives a line that reads back as `Dotted`. The checker has to find this,
  and the writer has to refuse it. A mail with such a line is otherwise cut short, or lets its author give commands.
- `Dotted` with an empty `rest` is the end of the mail. That is a decision, so it is the conversation's.
- `gap` and `end` have no meaning of their own, so they are better written as `skip`, which keeps them out of the Elm type.
- **Open:** `until(crlf)` uses up the line break, and `verb` must stop before it and leave it. One word cannot do both.

## Not tried yet

- A field that decides what the fields before it mean: `kind : peek(u8) at(3)`, three bytes further on. Every branch then
  needs that field in that place, or what is written reads back as something else.
- Fields smaller than a byte, such as flags, and the order of bits, which messages on a CAN bus need.
- The order of a number of 64 bits in four registers.
- A message inside itself, such as a list in a list.

## What is checked

- No two branches fit the same input, and every other input has an answer.
- A length or count is known before it is used, and nothing is read past the end.
- Whatever is written reads back as the same value. What would not is refused.
- Every error names the field and the byte.
- Reading ends, and holds no more than a known number of bytes.

## Byte order

`order(...)` can stand on the grammar, a message, a branch or a field. The nearest one holds, also for the messages inside.
Without any, a number of more than one byte is refused: a forgotten order gives wrong numbers and no error.

The message may decide it, as in a TIFF file:

```text
message Tiff
    mark : char repeat(2)
    switch(mark)
        "II" Body order(little)
        "MM" Body order(big)
```

Or the device does. Modbus has no numbers of 32 bits, so makers put them in two registers, in the order that they like. The
four ways are known by letters: `abcd`, `cdab`, `badc` and `dcba`.

```text
message Temperature input(wiring : Order)
    value : f32 order(wiring)
```

The order has to be known before the first number that needs it. Whether it is the right one for a device cannot be checked.
A tool could show one known value in all four.

## Questions and their replies

A request names its reply, so that one can never be taken for another:

```text
message ReadHoldingRegisters reply(Registers)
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

An upgrade moves the open questions with the rest of the state.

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

## What exists

| | Reads and writes | State machine | Proofs |
| --- | --- | --- | --- |
| [RecordFlux](https://docs.adacore.com/live/wave/recordflux/html/recordflux_ug/20-overview.html) (SPARK) | Yes | In a language of its own | Yes |
| [EverParse 3D](https://project-everest.github.io/everparse/3d.html) (C) | Mostly checks input | No | Yes |
| [Spicy](https://docs.zeek.org/projects/spicy) (C++) | Reads | Code in hooks inside the grammar | No |
| [Kaitai Struct](https://doc.kaitai.io/serialization.html) (many) | Writes only in Java and Python | No | No |

RecordFlux is nearest, and is to be read before the grammar is settled: what its messages can say, and which mistakes in a
specification it finds. Its state machines are a second language; here they are Elm, which has a checker and a prover already.

## Before it is built

1. Settle the two open points on text.
2. Write the driver, so that the state machines in [examples/protocol](../examples/protocol) reach a real line. If that is not
   clearly simpler than `Modbus.fs`, a grammar in front of it will not help.
3. Then the grammar itself, with Modbus TCP as its first user and the tests that `Modbus.fs` passes today.
