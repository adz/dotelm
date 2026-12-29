---
id: DRAFT-11
title: A recursion limit with its own fault
status: Draft
assignee: []
created_date: '2026-12-29T12:04:29Z'
updated_date: '2026-12-29T12:27:55Z'
field_updated_at:
  status: '2026-12-29T12:27:55.447Z'
  content: '2026-12-29T12:27:55.447Z'
labels:
  - native
  - compiler
milestone: m-7
dependencies: []
priority: medium
ordinal: 57000
workflow_history:
  - at: '2026-12-29T12:04:29Z'
    status: To Do
  - at: '2026-12-29T12:27:55Z'
    from: To Do
    status: Later
  - at: '2026-12-29T12:31:06Z'
    from: Later
    status: Draft
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A limit on recursion with a fault of its own, and stopping a long calculation. Neither ever supports a proof.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Recursion past a limit faults with its own message
- [ ] #2 A long calculation can be stopped
<!-- AC:END -->
