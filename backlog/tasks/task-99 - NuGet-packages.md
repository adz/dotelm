---
id: TASK-99
title: NuGet packages
status: To Do
assignee: []
created_date: '2026-12-29T12:04:33Z'
updated_date: '2026-12-31T03:17:30Z'
field_updated_at:
  content: '2026-12-31T03:17:30.424Z'
labels:
  - release
milestone: m-12
dependencies: []
priority: medium
ordinal: 99000
workflow_history:
  - at: '2026-12-29T12:04:33Z'
    status: To Do
  - at: '2026-12-31T03:17:30Z'
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
NuGet packages, with a version a project pins: dotelm as a .NET tool, and DotElm.Build for who only builds a C# or F# solution with Elm in it.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The dotelm .NET tool package exists
- [ ] #2 The DotElm.Build package exists
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
The .NET tool is made and tried by the release workflow since 0.2.0. DotElm.Build is still open.
<!-- SECTION:NOTES:END -->
