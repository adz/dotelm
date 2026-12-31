---
id: TASK-134
title: A shared codec made of derived functions is proved
status: Done
assignee:
  - Duo
created_date: '2026-12-31T06:19:50Z'
updated_date: '2026-12-31T08:18:16Z'
field_updated_at:
  status: '2026-12-31T08:18:16.611Z'
  assignee: '2026-12-31T07:59:45.782Z'
  content: '2026-12-31T08:18:16.611Z'
labels:
  - json
  - prover
milestone: m-0
dependencies: []
references:
  - TASK-127
priority: high
type: enhancement
ordinal: 128500
workflow_history:
  - at: '2026-12-31T06:19:50Z'
    status: To Do
  - at: '2026-12-31T07:39:42Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T08:18:16Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
`lineCodec : Codec Line`, made of `lineFromJson` and `lineToJson`, is refused although nobody uses it wrongly. TASK-127 made that so: `encode lineCodec empty` was proved with a count of 0, and the prover asks for nothing where another definition takes a codec and writes with it. Using the codec inside one definition works.

The rule has to be asked wherever a value goes into the codec, also in another module. Then the definition itself is right.

Open question for the owner: whether `deriving` should write such a codec itself, as `lineCodec` beside `lineFromJson` and `lineToJson`.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A codec of a type with a rule that is a definition of its own, made of the derived reader and writer, is proved
- [x] #2 A value that goes into it is asked for the rule, in the same module and in others, also through functions such as encode
- [x] #3 The wrong programs of TASK-127 stay refused
- [x] #4 docs/checks.md says where the rule is asked
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
A codec that is a definition of its own is proved, and the rule is asked wherever a value goes into it: in the same module, in another one, through functions such as encode, records, let and case. Where a codec goes to a place that cannot be followed, such as a function of a library or a constructor, it is refused there and not where it is made. Tests: kept/Shares.elm, 20 right and 49 wrong uses.

Left open: whether deriving should write lineCodec itself. It would need a codec type that deriving knows, and one line by hand does the same now.
<!-- SECTION:FINAL_SUMMARY:END -->
