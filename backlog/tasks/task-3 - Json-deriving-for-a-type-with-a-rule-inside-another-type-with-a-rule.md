---
id: TASK-3
title: Json deriving for a type with a rule inside another type with a rule
status: To Do
assignee: []
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-29T12:11:10Z'
field_updated_at:
  content: '2026-12-29T12:11:10.298Z'
labels:
  - json
  - prover
milestone: m-0
dependencies:
  - TASK-2
priority: high
ordinal: 3000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Deriving is refused for a type that has a rule inside another type that has a rule. Make Json derive for it.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A type with a rule inside another type with a rule derives
- [ ] #2 Its rules are checked when the JSON is read
<!-- AC:END -->
