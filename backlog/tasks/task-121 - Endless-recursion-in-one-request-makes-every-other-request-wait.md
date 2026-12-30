---
id: TASK-121
title: Endless recursion in one request makes every other request wait
status: To Do
assignee: []
created_date: '2026-12-30T22:42:00Z'
labels:
  - runtime
dependencies: []
priority: medium
ordinal: 121000
workflow_history:
  - at: '2026-12-30T22:42:00Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A web server on .NET with dotelm 0.2.0, two cores, about 4,800 requests a second. One request a second that recurses without end gets status 500, as it should, but the other requests then wait up to 290 ms, and 1,058 ms in a program compiled ahead of time. The rate falls from 4,800 to 560 and 230 a second. An ordinary fault, a number that gets too large, 20 times a second disturbs nobody: slowest answer 1.8 ms. The cause is not known yet.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The cause is written here
- [ ] #2 The slowest of the other answers stays below 20 ms with one endless recursion a second
<!-- AC:END -->
