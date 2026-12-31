---
id: TASK-108
title: Fix the Axial.Telemetry fault
status: In Progress
assignee:
  - X13
created_date: '2026-12-29T12:04:34Z'
updated_date: '2026-12-31T07:59:42Z'
field_updated_at:
  status: '2026-12-31T07:47:35.958Z'
  labels: '2026-12-29T12:25:35.851Z'
  content: '2026-12-31T03:26:03.105Z'
  assignee: '2026-12-31T07:59:42.817Z'
labels:
  - axial
  - owner-decides
milestone: m-14
dependencies: []
priority: high
ordinal: 4000
workflow_history:
  - at: '2026-12-29T12:04:34Z'
    status: To Do
  - at: '2026-12-31T07:47:35Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A fault in Axial.Telemetry leaves an ended activity current. Fix it in the Axial repository.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 An ended activity is no longer left current
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
The owner said yes on 31 December.
<!-- SECTION:NOTES:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:34Z

> May this be fixed and pushed in Axial? Recommended: yes, it is a plain fault: later work is recorded under an activity that has ended.

Answered 2026-12-31T00:08:16Z

> Yes
<!-- SECTION:QUESTIONS:END -->
