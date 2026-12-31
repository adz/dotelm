---
id: TASK-40
title: A control loop in C called from .NET
status: To Do
assignee: []
created_date: '2026-12-29T12:04:27Z'
updated_date: '2026-12-31T12:30:06Z'
field_updated_at:
  content: '2026-12-31T12:30:06.693Z'
  labels: '2026-12-31T12:30:06.693Z'
labels:
  - control
  - native
milestone: m-5
dependencies: []
priority: high
ordinal: 40000
workflow_history:
  - at: '2026-12-29T12:04:27Z'
    status: To Do
  - at: '2026-12-31T03:17:30Z'
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Try a control loop in C called from .NET, with the heated tank, and measure whether its scans stay on time, stopping if they do not. The owner decides before it is tried.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [ ] #2 Scan times are measured
- [ ] #3 It stops if the scans do not stay on time
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
The owner said yes on 30 December.
<!-- SECTION:NOTES:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:32Z

> May this be tried? A small loop in C reads and writes at fixed times, and .NET calculates beside it. If its scans are not on time, it stops there. Recommended: yes, because scan times are what .NET alone can't promise.

Answered 2026-12-30T02:01:55Z

> yes you should do it
<!-- SECTION:QUESTIONS:END -->
