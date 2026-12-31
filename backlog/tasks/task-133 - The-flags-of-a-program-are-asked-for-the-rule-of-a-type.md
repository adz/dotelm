---
id: TASK-133
title: The flags of a program are asked for the rule of a type
status: In Progress
assignee: []
created_date: '2026-12-31T06:19:50Z'
updated_date: '2026-12-31T06:42:57Z'
field_updated_at:
  status: '2026-12-31T06:42:57.070Z'
labels:
  - prover
milestone: m-3
dependencies: []
references:
  - TASK-127
priority: high
type: bug
ordinal: 127500
workflow_history:
  - at: '2026-12-31T06:19:50Z'
    status: To Do
  - at: '2026-12-31T06:42:57Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
`main : Program { name : String, count : Int } Int Msg` with `init : Line -> ( Int, Cmd Msg )` is proved, and `Line` has the rule `count >= 1`. The flags come from outside, and nothing checks the rule, so `init` can get a `Line` that breaks it. The type `Program Line Int Msg` may have the same fault.

Found while trying wrong programs for TASK-127. Flags from outside are the same as Json from outside: they have to be read.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A program whose init takes a type with a rule, while its type gives the flags as a plain record, is refused
- [ ] #2 The same is refused when the type of the program names the ruled type, and when the ruled type is inside a list, a record or a custom type of the flags
- [ ] #3 A program that reads its flags with a derived reader, or takes a plain record and checks it, is accepted
- [ ] #4 The refusal says that flags come from outside, and what to do
<!-- AC:END -->
