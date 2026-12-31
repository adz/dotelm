---
id: TASK-130
title: Errors about derived code name the field and one cause
status: In Progress
assignee:
  - Duo
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T09:49:51Z'
field_updated_at:
  assignee: '2026-12-31T07:59:46.119Z'
  status: '2026-12-31T09:49:51.312Z'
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
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
When dotelm check refuses derived code, the messages speak of functions that nobody wrote, and one cause can give several of them. Say it once, at the deriving line, with the field that it is about and what to do.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 One cause gives one message
- [ ] #2 The message names the type and the field, and points at the deriving line
- [ ] #3 The message has a hint that can be followed in the module itself
- [ ] #4 The text of each such message has a test
<!-- AC:END -->
