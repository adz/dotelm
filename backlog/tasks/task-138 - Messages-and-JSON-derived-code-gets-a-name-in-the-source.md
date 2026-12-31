---
id: TASK-138
title: 'Messages and JSON: derived code gets a name in the source'
status: To Do
assignee:
  - X13
created_date: '2026-12-31T09:58:36Z'
updated_date: '2026-12-31T10:08:55Z'
field_updated_at:
  content: '2026-12-31T10:08:55.168Z'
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
The owner dislikes three things about the message grammar: its name, that a command has to be run again after each change, and the names it makes, such as `readReadCoils`. The names that `deriving Json` makes are not liked either: functions appear that nobody wrote.

A proposal, not agreed. A derived value has a name and a signature like any other, and its body says who writes it, as `dotnet` does (TASK-9):

```elm
line : Json Line
line =
    derive Json.codec


readCoils : Wire ReadCoils
readCoils =
    derive Wire.codec """
        function : u8 = 0x01
        address  : u16
        count    : u16 range(1..2000)
        """
```

One value reads and writes: `Json.read line text`, `Json.write line value`. It would replace the line `deriving`, and with it the questions about its names (TASK-115). The compiler hands the type and the text to the library, and knows nothing of JSON or protocols.

To settle: a reply that needs the request to be read, frames around any message, Decoder and Value of elm/json, and what happens to a grammar in a file.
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
<!-- SECTION:NOTES:END -->
