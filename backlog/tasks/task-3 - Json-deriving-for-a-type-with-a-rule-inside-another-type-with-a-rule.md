---
id: TASK-3
title: Json deriving for a type with a rule inside another type with a rule
status: In Progress
assignee: []
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-31T03:26:04Z'
field_updated_at:
  content: '2026-12-31T03:26:04.565Z'
  status: '2026-12-31T03:26:04.565Z'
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
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Deriving is refused for a type that has a rule inside another type that has a rule. Make Json derive for it.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A type with a rule inside another type with a rule derives
- [x] #2 Its rules are checked when the JSON is read
- [ ] #3 dotelm check accepts the code that deriving wrote for such a type
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Tried on 31 Dec at 0053ebe: an `Order` with a rule, holding a `Line` with a rule, derives, runs, and refuses bad JSON of both with its place. `dotelm check` still refuses the written reader (Q002): it takes the `Line` it is given as any value, so `count = 0`. Probably close to TASK-1.

Another agent has taken this one. TASK-1 is left alone meanwhile, because both change src/DotElm.InElm/src/Proof/.
<!-- SECTION:NOTES:END -->
