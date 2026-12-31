---
id: TASK-77
title: No leftover .tmp and .making files
status: Done
assignee:
  - Duo
created_date: '2026-12-29T12:04:31Z'
updated_date: '2026-12-31T13:00:15Z'
field_updated_at:
  status: '2026-12-31T12:59:29.907Z'
  assignee: '2026-12-31T07:59:47.859Z'
  content: '2026-12-31T13:00:15.072Z'
labels:
  - tests
milestone: m-9
dependencies: []
priority: medium
ordinal: 77000
workflow_history:
  - at: '2026-12-29T12:04:31Z'
    status: To Do
  - at: '2026-12-31T12:45:59Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T12:59:29Z'
    from: In Progress
    status: Done
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Tests leave .tmp and .making files behind.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A test run leaves no .tmp or .making files
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
The .making file that marks who makes the compiler goes once it is made. Two whole runs of all tests left no .making and no .tmp file. A run that is stopped in the middle can still leave empty .tmp files in the folder for temporary files, one for each file that a simulated disk had open.
<!-- SECTION:FINAL_SUMMARY:END -->
