---
id: TASK-135
title: A web program watches every folder below the one it is started in
status: Done
assignee:
  - X13
created_date: '2026-12-31T07:47:36Z'
updated_date: '2026-12-31T08:43:51Z'
field_updated_at:
  assignee: '2026-12-31T07:59:43.524Z'
  status: '2026-12-31T08:43:51.488Z'
  content: '2026-12-31T08:43:51.488Z'
labels: []
dependencies: []
priority: high
type: bug
ordinal: 132000
workflow_history:
  - at: '2026-12-31T07:47:36Z'
    status: In Progress
  - at: '2026-12-31T08:43:51Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
ASP.NET Core looks for settings files where a program is started, and watches that folder and all below it for changes. dotelm never reads such files. A program started in a large folder can take every file watch that the user may have, and other programs then cannot watch files.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A web program starts without watching any file
- [x] #2 The web example does the same
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Published on 31 Dec. Web programs start from ASP.NET Core's empty builder: no settings files are read and no folder is watched. Tests for the package and for the example failed before.
<!-- SECTION:FINAL_SUMMARY:END -->
