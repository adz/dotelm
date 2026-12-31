---
id: TASK-133
title: The flags of a program are asked for the rule of a type
status: Done
assignee:
  - Duo
created_date: '2026-12-31T06:19:50Z'
updated_date: '2026-12-31T07:59:49Z'
field_updated_at:
  status: '2026-12-31T07:11:08.654Z'
  content: '2026-12-31T07:11:08.654Z'
  assignee: '2026-12-31T07:59:49.743Z'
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
  - at: '2026-12-31T07:11:08Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
`main : Program { name : String, count : Int } Int Msg` with `init : Line -> ( Int, Cmd Msg )` is proved, and `Line` has the rule `count >= 1`. The flags come from outside, and nothing checks the rule, so `init` can get a `Line` that breaks it. The type `Program Line Int Msg` may have the same fault.

Found while trying wrong programs for TASK-127. Flags from outside are the same as Json from outside: they have to be read.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A program whose init takes a type with a rule, while its type gives the flags as a plain record, is refused
- [x] #2 The same is refused when the type of the program names the ruled type, and when the ruled type is inside a list, a record or a custom type of the flags
- [x] #3 A program that reads its flags with a derived reader, or takes a plain record and checks it, is accepted
- [x] #4 The refusal says that flags come from outside, and what to do
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
The flags of a program keep no rule now, whatever its type says:

- What `init` needs of them is asked for every value, also through a lambda, a partial call, `>>`, a `let` or a function of your own that makes the program.
- A program whose type names the ruled type as its flags, or a type that holds it, is refused.
- The answer says that flags come from outside, and to read or test them in `init`.

The same gap was there for the model and the messages: `Program () { name : String, count : Int } Msg` with `update : Msg -> Line -> ..` was proved, and so was a program without a signature. Now the rule is asked where the value is made when the signature names the type, and for every value otherwise.

33 wrong programs are refused and 9 right ones pass, in `Flags.elm` and `Programs.elm`.
<!-- SECTION:FINAL_SUMMARY:END -->
