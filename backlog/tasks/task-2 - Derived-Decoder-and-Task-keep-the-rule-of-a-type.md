---
id: TASK-2
title: Derived Decoder and Task keep the rule of a type
status: Done
assignee: []
created_date: '2026-12-29T12:04:22Z'
updated_date: '2026-12-30T03:39:58Z'
field_updated_at:
  status: '2026-12-30T03:39:58.896Z'
  content: '2026-12-30T03:39:58.896Z'
labels:
  - json
  - prover
milestone: m-0
dependencies:
  - TASK-1
priority: high
ordinal: 2000
workflow_history:
  - at: '2026-12-29T12:04:22Z'
    status: To Do
  - at: '2026-12-29T21:18:03Z'
    from: To Do
    status: In Progress
  - at: '2026-12-30T03:39:58Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A signature with Decoder Line or Task e Line has to mean that only right lines come out. Where one is made that is checked, so Decode.map2 Line string int is refused with an example. Where one is used, the prover can then rely on it. The owner has agreed: a rule is never left out without saying so.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A derived decoder refuses a value that breaks the invariant instead of warning
- [x] #2 A derived task refuses it too
- [x] #3 A test covers both
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
A value inside another type, as in Decoder Line, Task e Line or Cmd Msg, keeps the rule of its type. What breaks it is refused where it is made, and an argument is asked at the call. An app counts on the rules of its model and messages. What the check cannot follow is refused, with what to write instead.
<!-- SECTION:FINAL_SUMMARY:END -->
