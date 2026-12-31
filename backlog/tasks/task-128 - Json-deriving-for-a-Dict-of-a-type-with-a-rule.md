---
id: TASK-128
title: Json deriving for a Dict of a type with a rule
status: In Progress
assignee: []
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T06:02:57Z'
field_updated_at:
  status: '2026-12-31T06:02:57.866Z'
labels:
  - json
  - prover
milestone: m-0
dependencies:
  - TASK-116
references:
  - TASK-3
priority: high
ordinal: 127000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
  - at: '2026-12-31T06:02:57Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Json derives code for a type that holds a Dict of a type with a rule, and dotelm check refuses both the reader and the writer. The code is right: the prover does not know that what comes out of a Dict was put in. The function Dict.fromList is Elm, so TASK-116 may give it that. The function keyValuePairs of elm/json is not, and needs a promise of its own.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 dotelm check accepts the derived reader of a type that holds a Dict of a type with a rule
- [ ] #2 dotelm check accepts the derived writer of such a type
- [ ] #3 A reader that puts a value which breaks the rule into the Dict is refused
- [ ] #4 docs/deriving.md no longer names this as refused
<!-- AC:END -->
