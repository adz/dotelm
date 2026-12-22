# A grammar for messages

**Open:** a design on paper. Nothing of it is built, and nothing here has been run.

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
| `switch(u8)`, `else` | What is read here decides what follows |
| `peek(u8)` | Looks without using it up |
| `input(asked : ReadRegisters)` | Something that the conversation knows |

A length or count is said once. `values : u16 repeat(count)` is enough to read, and to work out `count` when writing.

## Modbus TCP

```text
frame Tcp
    transaction : u16
    protocol    : u16 = 0
    length      : u16
    unit        : u8
    body        : Request size(length - 1)

message Request switch(u8)
    0x03 ReadRegisters
        address : u16
        count   : u16 range(1..125)
    0x10 WriteRegisters
        address : u16
        count   : u16 range(1..123)
        bytes   : u8 = count * 2
        values  : u16 repeat(count)

message Reply input(asked : ReadRegisters) switch(u8)
    0x03 Registers
        bytes   : u8 = asked.count * 2
        values  : u16 repeat(asked.count)
    0x83 Refused
        reason  : u8
    else Unknown
        rest    : u8 until(end)
```

## Modbus on a serial line

The same messages in another frame. It has no length: a frame ends when the line is silent for a while.

```text
frame Serial ends(silence)
    unit : u8
    body : Request until(end)
    crc  : u16le = Crc.modbus(unit, body)
```

What it showed:

- `ends(silence)` is a new word. How long the silence is depends on the speed of the line, so the driver decides that.
- `until(end)` is followed by `crc`. It has to mean the end of the frame less what still follows, which the checker can work
  out only when that has a fixed size, and must refuse otherwise.
- A checksum is over bytes, not over values. `Crc.modbus` gets the bytes that `unit` and `body` were read from.

## MIDI

```text
message Event input(last : Status) switch(peek(u8))
    0x80..0xEF Fresh
        status : Status
        data   : u8 repeat(status.dataLength)
    0x00..0x7F Running
        data   : u8 repeat(last.dataLength)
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
message Command switch(text until(crlf, " ") max(12) anyCase)
    "HELO" Hello
        gap    : char = " "
        domain : char until(crlf) max(255)
    "MAIL" From
        gap    : text = " FROM:<"
        sender : char until(">") max(254)
        end    : text until(crlf) max(200)
    "DATA" Data
        end    : text = crlf
    else Unknown
        rest   : char until(crlf) max(507)
```

The text of a mail. A line with only `.` ends it, so a line that begins with `.` is sent with one more.

```text
message MailLine switch(peek(char))
    "." Dotted
        dot  : char = "."
        rest : char until(crlf) max(998)
    else Plain
        text : char until(crlf) max(998)
```

What it showed:

- `max(...)` is a new word, and not a choice: without it a sender that never ends its line fills the memory. The checker asks for
  it at every `until` that is not already inside a `size`.
- `anyCase` is a new word, because `MAIL` and `mail` are the same command.
- Writing `Plain` with a text that begins with `.` gives a line that reads back as `Dotted`. The checker has to find this,
  and the writer has to refuse it. A mail with such a line is otherwise cut short, or lets its author give commands.
- `Dotted` with an empty `rest` is the end of the mail. That is a decision, so it is the conversation's.
- **Open:** `gap` and `end` have no meaning of their own, and should not become fields of the Elm type. Perhaps a line
  without a name: `" FROM:<"`.
- **Open:** `until(crlf)` uses up the line break, and `switch(text until(crlf, " "))` must not. One word cannot do both.

## What is checked

- No two branches fit the same input, and every other input has an answer.
- A length or count is known before it is used, and nothing is read past the end.
- Whatever is written reads back as the same value. What would not is refused.
- Every error names the field and the byte.
- Reading ends, and holds no more than a known number of bytes.

## Before it is built

1. Settle the two open points on text.
2. Write the Modbus conversation in Elm against types written by hand. If that is not clearly simpler than `Modbus.fs`, a
   grammar in front of it will not help.
3. Then the grammar itself, with Modbus TCP as its first user and the tests that `Modbus.fs` passes today.
