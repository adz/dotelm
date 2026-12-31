---
id: TASK-135
title: A web program watches every folder below the one it is started in
status: In Progress
assignee:
  - X13
created_date: '2026-12-31T07:47:36Z'
updated_date: '2026-12-31T07:59:43Z'
field_updated_at:
  assignee: '2026-12-31T07:59:43.524Z'
labels: []
dependencies: []
priority: high
type: bug
ordinal: 132000
workflow_history:
  - at: '2026-12-31T07:47:36Z'
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
ASP.NET Core looks for settings files where a program is started, and watches that folder and all below it for changes. dotelm never reads such files. A program started in a large folder can take every file watch that the user may have, and other programs then cannot watch files.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A web program starts without watching any file
- [ ] #2 The web example does the same
<!-- AC:END -->
