---
id: TASK-3
title: Json deriving for a type with a rule inside another type with a rule
status: Done
assignee:
  - Duo
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-31T07:59:48Z'
field_updated_at:
  status: '2026-12-31T04:18:49.379Z'
  content: '2026-12-31T04:18:49.379Z'
  assignee: '2026-12-31T07:59:48.888Z'
labels:
  - json
  - prover
milestone: m-0
dependencies:
  - TASK-2
references:
  - TASK-1
priority: high
ordinal: 8000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
  - at: '2026-12-31T03:18:00Z'
    checked: {ac: [1, 2]}
  - at: '2026-12-31T03:26:04Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T04:18:49Z'
    from: In Progress
    status: Done
    checked: {ac: [3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Deriving is refused for a type that has a rule inside another type that has a rule. Make Json derive for it.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A type with a rule inside another type with a rule derives
- [x] #2 Its rules are checked when the JSON is read
- [x] #3 dotelm check accepts the code that deriving wrote for such a type
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
A function that needs a rule, handed to a decoder or a task, is asked about what the other arguments of the call give (Proof/Handed.elm).

Still refused, and not part of this: `Json` for a `Dict` of a type with a rule, where the writer is refused too, and for a type with a rule that holds one that both contains itself and has a rule inside. docs/deriving.md says so.

TASK-1 can go on: nothing else is open in src/DotElm.InElm/src/Proof/.
<!-- SECTION:NOTES:END -->
