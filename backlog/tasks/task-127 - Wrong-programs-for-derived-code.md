---
id: TASK-127
title: Wrong programs for derived code
status: Done
assignee:
  - Duo
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T07:59:49Z'
field_updated_at:
  status: '2026-12-31T05:32:51.836Z'
  content: '2026-12-31T05:32:51.836Z'
  assignee: '2026-12-31T07:59:49.235Z'
labels:
  - json
  - prover
milestone: m-0
dependencies: []
references:
  - TASK-3
priority: high
type: task
ordinal: 126000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
  - at: '2026-12-31T05:04:18Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T05:32:51Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A wrong program that dotelm check proves is worse than a right one that it refuses. TASK-3 found two that were proved: a decoder made from a function handed on as a value, and one made step by step with Decode.succeed. Try the other ways to break the rule of a type in code that deriving writes, or that is written by hand beside it. What is accepted wrongly is repaired here.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Each way that elm/json and Json.and give to make a decoder has a wrong program that is refused
- [x] #2 Wrong writers, and wrong libraries for a deriving line, are refused too
- [x] #3 Every wrong program that was proved is refused now, and its right twin still passes
- [x] #4 Each of these programs is a test
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
115 programs are tests now, 96 of them wrong. Two kinds were proved and are refused now:

- Something written with a codec that holds a derived writer, such as `encode (codec lineFromJson lineToJson) empty`. The type of the codec did not show that it also takes a `Line`.
- A function that gives a value to the function it is given, such as `cont (\go -> go empty)` as a `Cont Line Int`.

The right twin of each passes. Still refused, though right: a definition that gives others a codec with a derived writer, because nothing would check what they write with it.
<!-- SECTION:FINAL_SUMMARY:END -->
