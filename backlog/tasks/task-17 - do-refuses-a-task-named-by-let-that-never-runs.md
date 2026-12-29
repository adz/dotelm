---
id: TASK-17
title: do refuses a task named by let that never runs
status: To Do
assignee: []
created_date: '2026-12-29T12:04:24Z'
labels:
  - language
  - compiler
milestone: m-1
dependencies: []
priority: medium
ordinal: 17000
workflow_history:
  - at: '2026-12-29T12:04:24Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A task named by let that never runs is accepted silently. Refuse it.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 dotelm check refuses a task bound by let that never runs
- [ ] #2 The error says where and why
<!-- AC:END -->
