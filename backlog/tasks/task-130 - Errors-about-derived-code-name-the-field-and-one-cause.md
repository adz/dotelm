---
id: TASK-130
title: Errors about derived code name the field and one cause
status: Done
assignee:
  - Duo
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T10:26:01Z'
field_updated_at:
  status: '2026-12-31T10:26:01.802Z'
  assignee: '2026-12-31T07:59:46.119Z'
  content: '2026-12-31T10:26:01.802Z'
labels:
  - json
  - prover
milestone: m-0
dependencies: []
references:
  - TASK-3
priority: medium
ordinal: 129000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
  - at: '2026-12-31T09:49:51Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T10:26:01Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
When dotelm check refuses derived code, the messages speak of functions that nobody wrote, and one cause can give several of them. Say it once, at the deriving line, with the field that it is about and what to do.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 One cause gives one message
- [x] #2 The message names the type and the field, and points at the deriving line
- [x] #3 The message has a hint that can be followed in the module itself
- [x] #4 The text of each such message has a test
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Each mistake around a line deriving is told once, at that line, with the type and the field, and with a hint for that very mistake: a type that JSON can't write, functions that are not there for a type, a function by hand that does not fit, a line deriving in a wrong place, and a rule that can fault. A library gives its own hint on the lines below its reason. The words of each message are in DerivingTests. Of several fields that can't be written, only the first is told. Fixed along the way: dotelm derived with an unknown name ended in an exception.
<!-- SECTION:FINAL_SUMMARY:END -->
