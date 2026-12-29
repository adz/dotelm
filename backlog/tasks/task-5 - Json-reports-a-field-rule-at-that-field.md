---
id: TASK-5
title: Json reports a field rule at that field
status: Done
assignee: []
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-29T12:17:22Z'
field_updated_at:
  status: '2026-12-29T12:17:22.471Z'
  content: '2026-12-29T12:17:22.471Z'
labels:
  - json
milestone: m-0
dependencies: []
priority: medium
ordinal: 5000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
  - at: '2026-12-29T12:11:03Z'
    from: To Do
    status: In Progress
    checked: {ac: [1]}
  - at: '2026-12-29T12:17:22Z'
    from: In Progress
    status: Done
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A rule about one field is reported at the whole object, not at the field it is about. Report it at the field.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 An error about one field names that field and where it is
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Json.readAll gives every problem with its path; docs/deriving.md describes it.
<!-- SECTION:FINAL_SUMMARY:END -->
