---
id: TASK-12
title: Memory given back per scan in native programs
status: To Do
assignee: []
created_date: '2026-12-29T12:04:24Z'
labels:
  - native
  - language
  - owner-decides
milestone: m-1
dependencies: []
priority: medium
ordinal: 12000
workflow_history:
  - at: '2026-12-29T12:04:24Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Native programs that run long give memory back only after a step. Count who holds each value so memory is given back per scan. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 A long-running native program gives memory back per scan
- [ ] #3 The speed is measured
<!-- AC:END -->
