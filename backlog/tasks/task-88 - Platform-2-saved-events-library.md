---
id: TASK-88
title: 'Platform 2: saved events library'
status: To Do
assignee:
  - X13
created_date: '2026-12-29T12:04:32Z'
updated_date: '2026-12-31T12:30:07Z'
field_updated_at:
  assignee: '2026-12-31T07:59:44.049Z'
  labels: '2026-12-31T07:58:20.141Z'
  content: '2026-12-31T12:30:07.638Z'
labels:
  - native
  - simulation
  - owner-decides
  - platform
milestone: m-16
dependencies: []
priority: medium
ordinal: 11000
workflow_history:
  - at: '2026-12-29T12:04:32Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Saved events, as a library for every project: a program saves each thing that happened and works out its state from that. Tested with Simulate, power cuts included. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 A program saves each event and works out its state from them
- [ ] #3 It is tested with Simulate, power cuts included
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:34Z

> When shall we go through the design? First to decide: are events kept in a file, in a database, or is that the choice of the program? Recommended: a file first, behind functions that a database can take over.
<!-- SECTION:QUESTIONS:END -->
