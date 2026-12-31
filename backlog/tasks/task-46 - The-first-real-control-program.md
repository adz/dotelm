---
id: TASK-46
title: The first real control program
status: To Do
assignee: []
created_date: '2026-12-29T12:04:27Z'
updated_date: '2026-12-31T03:17:43Z'
field_updated_at:
  content: '2026-12-31T03:17:43.078Z'
labels:
  - control
  - owner-decides
milestone: m-5
dependencies:
  - TASK-41
  - TASK-43
  - TASK-44
  - TASK-40
priority: medium
ordinal: 46000
workflow_history:
  - at: '2026-12-29T12:04:27Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The first real control program, on a machine and scan time the owner chooses (100, 10 or 1 ms). It needs the design of kept values, alarms and manual mode.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 The program runs on the chosen machine at the chosen scan time
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:32Z

> Which machine or process comes first? Recommended: something small and slow that does no harm when it stops, such as a tank or a pump.

### Q2

Asked 2026-12-29T12:25:32Z

> How fast must its scan be: 100, 10 or 1 ms? Recommended: 100 ms to begin with.

Answered 2026-12-30T13:09:32Z

> 10 or its not worth it for C. 100 for dotnet
<!-- SECTION:QUESTIONS:END -->
