---
id: TASK-138
title: 'Messages and JSON: derived code gets a name in the source'
status: To Do
assignee:
  - X13
created_date: '2026-12-31T09:58:36Z'
updated_date: '2026-12-31T12:30:19Z'
field_updated_at:
  content: '2026-12-31T12:30:19.450Z'
labels: []
dependencies:
  - TASK-6
references:
  - TASK-115
  - TASK-85
priority: high
ordinal: 134000
workflow_history:
  - at: '2026-12-31T09:58:36Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
An idea that is being talked through with the owner. Nothing is decided.

The owner dislikes three things about the message grammar: its name, that a command has to be run again after each change, and the names it makes, such as `readReadCoils`. The names that `deriving Json` makes are not liked either: functions appear that nobody wrote.

The idea: a derived value has a name and a signature like any other. The protocol stays in a file of its own, which the owner likes, with its own editor support.

```elm
lineCodec : Json.Codec Line
lineCodec =
    derive Json.codec


modbus : Derive.File
modbus =
    Derive.file "modbus.protocol"


readCoilsCodec : Message.Codec ReadCoils
readCoilsCodec =
    derive Message.codec modbus


readCoilsReplyCodec : Int -> Message.Codec ReadCoilsReply
readCoilsReplyCodec =
    derive Message.codec modbus


tcpCodec : Message.Codec body -> Message.Codec (Tcp body)
tcpCodec =
    derive Message.codec modbus
```

- `Message.read codec bytes` and `Message.write codec value`. Types and cases are written by hand, and compared with the file.
- The type names the message in the file. `input(count)` there is an argument in the signature.
- `derive` and `Derive.file` are general. A special import for protocols was turned down as too specialised.
- It would replace the line `deriving`, and with it the questions about its names (TASK-115).
- A frame needs deriving for types with a variable (TASK-6).
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 The Modbus package uses it, and has no generated file
- [ ] #3 The Modbus tests pass unchanged in what they send and expect
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Talked through on 31 Dec. The owner understands and likes the JSON part, with the names of a codec. Building it is not agreed yet:

```elm
lineCodec : Json.Codec Line
lineCodec =
    derive Json.codec
```

`Json.write lineCodec line` and `Json.read lineCodec text`. A message is another codec for the same type, `Wire.Codec Line`, and needs the layout of the bytes as well. Next: go through messages in small steps, one example at a time, beginning with one request of Modbus.

The owner finds it off to write the fields in the file and again in Elm, and would rather have more made, under the name of a module. The idea now, not decided: each thing is written once. For JSON that is the Elm type. For messages it is the file, and the file is a module, as an Elm file is.

- `src/Modbus.protocol` is the module `Modbus`, with the frame `Tcp`, `tcpCodec` and `Reason`.
- Each exchange in it is a module below: `Modbus.ReadCoils` has `Request`, `requestCodec`, `Reply(..)` and `replyCodec`. The names are the same in each, so nothing is put in front, and two replies may both have `Refused`.
- Nothing is written to the project. The editor and `dotelm docs` show what is there.
- General: a library says in some way that it makes modules from files with an ending.

The idea after more talk on 31 Dec, still not decided. The file is a module, `src/Modbus.layout`, and gives a type and a codec for each layout: `Modbus.Request` and `Modbus.request`. Real bytes are fixed and not in the type, `=` is worked out, everything else is in the type as plain Int, List or Bool. Sizes such as U16 are only in the layout, never in Elm. Forms with braces, `<< >>` and signs were found ugly.

```text
-- What Modbus sends over TCP. The high byte of a number comes first.

big endian


layout Tcp body
    transaction   U16
    protocol      00 00
    length        U16 = 1 + size body
    unit          U8
    body


layout Request
    = ReadCoils
        function    01
        address     U16
        count       U16, 1 to 2000
    | ReadRegisters
        function    03
        address     U16
        count       U16, 1 to 125


layout CoilsReply count
    = Coils
        function    01
        length      U8 = size coils
        coils       count Bits
    | CoilsRefused
        function    81
        reason      Reason


layout RegistersReply count
    = Registers
        function    03
        length      U8 = size registers
        registers   count U16
    | RegistersRefused
        function    83
        reason      Reason


layout Reason
    = IllegalFunction   01
    | IllegalAddress    02
    | IllegalValue      03
    | Other             U8
```

The owner on 31 Dec: requests are easier as layouts of their own (`layout ReadCoils`) than as cases of one `Request`. In a real choice the byte stands beside its case (`= Coils 01`), without `by function`. And the owner worries that cases are lost which the grammar handles today.

They are, in what was shown. Without a form yet: numbers written as text (`digits`, `optional`, `then`), marks and escaping, `oneOf`, `untilEnd`, a choice made by a number that is not the first, several numbers for one case, the size of a body worked out backwards from its length when reading, and the reply that takes what it needs from the request. Before anything is decided, every grammar in the packages, documents and tests is written in the new form on paper. Nothing that works today may be lost.

Later on 31 Dec: the owner is not convinced yet that the JSON part is a cohesive design with the rest. It stays undecided as a whole.
<!-- SECTION:NOTES:END -->
