---
id: TASK-1
title: Close the prover gaps with derived elm/json code
status: In Progress
assignee: []
created_date: '2026-12-29T12:04:22Z'
labels:
  - prover
  - json
milestone: m-0
dependencies: []
priority: high
ordinal: 1000
workflow_history:
  - at: '2026-12-29T12:04:22Z'
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Derived JSON readers and functions passed as arguments leave gaps the prover cannot close. Close them so rules hold through the generated code and through functions given on.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Rules on a type are proved through its derived JSON decoder
- [ ] #2 Functions passed as arguments to a proved function no longer leave a gap
- [ ] #3 The prover scores in mise run check stay green
<!-- AC:END -->
