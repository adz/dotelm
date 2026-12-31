---
id: TASK-110
title: Publish Axial packages as soon as CI passes
status: Done
assignee:
  - X13
created_date: '2026-12-29T12:04:34Z'
updated_date: '2026-12-31T10:13:43Z'
field_updated_at:
  status: '2026-12-31T10:13:43.153Z'
  assignee: '2026-12-31T07:59:43.176Z'
  content: '2026-12-31T10:13:43.153Z'
labels:
  - axial
  - owner-decides
milestone: m-14
dependencies: []
priority: high
ordinal: 6000
workflow_history:
  - at: '2026-12-29T12:04:34Z'
    status: To Do
  - at: '2026-12-31T03:17:30Z'
    checked: {ac: [1]}
  - at: '2026-12-31T07:47:36Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T10:13:43Z'
    from: In Progress
    status: Done
    checked: {ac: [2]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Publish Axial packages as soon as CI has passed. The owner decides.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [x] #2 Axial packages are published when CI passes
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
The owner said yes on 31 December.

Pushed on 31 Dec: the packages wait for the tests and no longer for the documents. Only a real release can show it, so this stays open until 0.23.0 is out.
<!-- SECTION:NOTES:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Shown by the release of 0.23.0 on 31 Dec: the packages were on NuGet 21 minutes after the tag, and the whole release took 47. For 0.22.0 both took 65.
<!-- SECTION:FINAL_SUMMARY:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:35Z

> May Axial's packages be published as soon as its tests pass, with the documents built beside that? Recommended: yes, a release is then out sooner.

Answered 2026-12-31T00:07:25Z

> Yes
<!-- SECTION:QUESTIONS:END -->
