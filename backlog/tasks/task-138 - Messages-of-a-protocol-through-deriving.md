---
id: TASK-138
title: Messages of a protocol through deriving
status: To Do
assignee:
  - X13
created_date: '2026-12-31T09:58:36Z'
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
The owner dislikes three things about the message grammar: its name, that a command has to be run again after each change, and the names it makes, such as `readReadCoils` and `ReadCoilsReplyRefused`. The owner thinks of deriving.

A proposal, not agreed:

```elm
type alias ReadCoils =
    deriving Wire """
        function : u8 = 0x01
        address  : u16
        count    : u16
        """
    invariant { count } -> 1 <= count && count <= 2000
    { address : Int, count : Int }
```

It gives `readCoilsFromWire` and `readCoilsToWire`, named as `deriving Json` names its functions. Types and cases are written in Elm, so their names are chosen there. No file is made in the project.

The compiler hands the text to the library and knows nothing of protocols.

To settle: a reply that needs the request to be read, frames around any message (deriving for a type with a variable, TASK-6), and what happens to a grammar in a file.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 The Modbus package uses it, and has no generated file
- [ ] #3 The Modbus tests pass unchanged in what they send and expect
<!-- AC:END -->
