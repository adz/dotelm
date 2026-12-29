---
id: TASK-98
title: One folder for each system in several wrappings
status: To Do
assignee: []
created_date: '2026-12-29T12:04:33Z'
labels:
  - release
milestone: m-12
dependencies: []
priority: medium
ordinal: 98000
workflow_history:
  - at: '2026-12-29T12:04:33Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
One folder for each system, in several wrappings. scripts/package.sh and scripts/package-windows.sh make the folder once; the archive, the NuGet packages and those of operating systems hold that same folder and add nothing, so they cannot differ in what they do.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Every wrapping holds the same folder for a system
<!-- AC:END -->
