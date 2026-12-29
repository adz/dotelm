---
id: TASK-4
title: Json reports every problem with its path
status: Done
assignee: []
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-29T12:17:22Z'
field_updated_at:
  status: '2026-12-29T12:17:22.404Z'
  content: '2026-12-29T12:17:22.404Z'
labels:
  - json
milestone: m-0
dependencies: []
priority: medium
ordinal: 4000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
  - at: '2026-12-29T12:11:03Z'
    from: To Do
    status: In Progress
    checked: {ac: [1]}
  - at: '2026-12-29T12:11:10Z'
    checked: {ac: [2]}
  - at: '2026-12-29T12:17:22Z'
    from: In Progress
    status: Done
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Json reports only the first problem. After a failure it should walk again and report every problem, each with its path in the JSON.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 One failed decode lists every problem, not only the first
- [x] #2 Each problem names its path in the JSON
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Json.readAll gives every problem with its path; docs/deriving.md describes it.
<!-- SECTION:FINAL_SUMMARY:END -->
