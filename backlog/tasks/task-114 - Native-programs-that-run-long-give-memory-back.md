---
id: TASK-114
title: Native programs that run long give memory back
status: To Do
assignee: []
created_date: '2026-12-29T12:25:36Z'
labels:
  - native
  - compiler
milestone: m-7
dependencies: []
priority: medium
ordinal: 114000
workflow_history:
  - at: '2026-12-29T12:25:36Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Today a native program gives memory back only after a step. Counting who holds each value worked in a trial copy: far less memory, and up to twice as slow in the compiler. So only for programs that run long. The owner found the plan fine; how the compiler chooses has to be shown.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A program that runs for a day keeps its memory flat
- [ ] #2 The compiler and short programs are not slower
<!-- AC:END -->
