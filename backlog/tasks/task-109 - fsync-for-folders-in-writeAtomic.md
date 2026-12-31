---
id: TASK-109
title: fsync for folders in writeAtomic
status: In Progress
assignee:
  - X13
created_date: '2026-12-29T12:04:34Z'
updated_date: '2026-12-31T07:59:42Z'
field_updated_at:
  status: '2026-12-31T07:47:36.041Z'
  content: '2026-12-31T03:26:03.185Z'
  assignee: '2026-12-31T07:59:42.996Z'
labels:
  - axial
  - owner-decides
milestone: m-14
dependencies: []
priority: high
ordinal: 5000
workflow_history:
  - at: '2026-12-29T12:04:34Z'
    status: To Do
  - at: '2026-12-31T03:17:30Z'
    checked: {ac: [1]}
  - at: '2026-12-31T07:47:36Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
In Axial, fsync for folders in writeAtomic. The owner decides.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [ ] #2 writeAtomic fsyncs the folder
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
The owner said yes on 31 December.
<!-- SECTION:NOTES:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:35Z

> May writeAtomic also flush the folder? Without it a power cut can lose the new name of a file, and with it each write takes longer. Recommended: yes, as the function promises to be safe.

Answered 2026-12-31T00:08:00Z

> Yes
<!-- SECTION:QUESTIONS:END -->
