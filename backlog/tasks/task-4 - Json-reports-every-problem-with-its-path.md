---
id: TASK-4
title: Json reports every problem with its path
status: To Do
assignee: []
created_date: '2026-12-29T12:04:23Z'
labels:
  - json
milestone: m-0
dependencies: []
priority: medium
ordinal: 4000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Json reports only the first problem. After a failure it should walk again and report every problem, each with its path in the JSON.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 One failed decode lists every problem, not only the first
- [ ] #2 Each problem names its path in the JSON
<!-- AC:END -->
