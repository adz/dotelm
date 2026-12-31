---
id: TASK-129
title: Json deriving for a type with a rule that holds a recursive one with rules
status: In Progress
assignee: []
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T07:18:31Z'
field_updated_at:
  status: '2026-12-31T07:18:31.845Z'
labels:
  - json
  - prover
milestone: m-0
dependencies: []
references:
  - TASK-3
priority: high
ordinal: 128000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
  - at: '2026-12-31T07:18:31Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Json derives code for a type with a rule that holds one which both contains itself and has a rule inside, and dotelm check refuses it. The code is right, but the prover only follows such data to a small depth. It needs induction over the type: what the inner reader gives keeps the rule.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 dotelm check accepts the derived reader of such a type
- [ ] #2 dotelm check accepts the derived writer of such a type
- [ ] #3 A reader that breaks the rule only deep inside the data is refused
- [ ] #4 docs/deriving.md no longer names this as refused
<!-- AC:END -->
