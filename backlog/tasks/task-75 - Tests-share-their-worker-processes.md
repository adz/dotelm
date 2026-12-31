---
id: TASK-75
title: Tests share their worker processes
status: Done
assignee:
  - Duo
created_date: '2026-12-29T12:04:30Z'
updated_date: '2026-12-31T12:47:38Z'
field_updated_at:
  status: '2026-12-31T12:47:38.082Z'
  assignee: '2026-12-31T07:59:47.497Z'
  content: '2026-12-31T12:47:38.082Z'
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
  - at: '2026-12-31T12:47:38Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The two slowest test groups now run side by side: 1:48 instead of 3:27. Picking tests by changed function did not pay off. The idea left is that tests share their worker processes.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Tests share their worker processes
- [x] #2 The slow groups are faster than 1:48
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
One set of solvers and of processes that run rules serves all proofs of the tests. A process goes on with the next program instead of ending. On the same machine with 4 cores, ProvingAgainTests with TestingAgainTests went from 80 to 49 s, and all of DotElm.Tests from 482 to 440 s.
<!-- SECTION:FINAL_SUMMARY:END -->
