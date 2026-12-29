---
id: TASK-14
title: Errors that combine by themselves
status: To Do
assignee: []
created_date: '2026-12-29T12:04:24Z'
labels:
  - language
  - owner-decides
milestone: m-1
dependencies: []
priority: medium
ordinal: 14000
workflow_history:
  - at: '2026-12-29T12:04:24Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Errors that combine by themselves: waits. Several failed waits should combine into one error instead of only the first being reported.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 Several failed waits combine into one error
<!-- AC:END -->
