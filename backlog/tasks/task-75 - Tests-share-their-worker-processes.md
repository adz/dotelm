---
id: TASK-75
title: Tests share their worker processes
status: In Progress
assignee:
  - Duo
created_date: '2026-12-29T12:04:30Z'
updated_date: '2026-12-31T11:33:26Z'
field_updated_at:
  assignee: '2026-12-31T07:59:47.497Z'
  status: '2026-12-31T11:33:26.422Z'
labels:
  - tests
milestone: m-9
dependencies: []
priority: high
ordinal: 75000
workflow_history:
  - at: '2026-12-29T12:04:30Z'
    status: To Do
  - at: '2026-12-31T11:33:26Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The two slowest test groups now run side by side: 1:48 instead of 3:27. Picking tests by changed function did not pay off. The idea left is that tests share their worker processes.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Tests share their worker processes
- [ ] #2 The slow groups are faster than 1:48
<!-- AC:END -->
