---
id: DRAFT-43
title: A shared library through C
status: Draft
assignee: []
created_date: '2026-12-29T12:04:29Z'
updated_date: '2026-12-29T12:27:55Z'
field_updated_at:
  status: '2026-12-29T12:27:55.429Z'
  content: '2026-12-29T12:27:55.429Z'
labels:
  - native
milestone: m-7
dependencies: []
priority: medium
ordinal: 56000
workflow_history:
  - at: '2026-12-29T12:04:29Z'
    status: To Do
  - at: '2026-12-29T12:27:55Z'
    from: To Do
    status: Later
  - at: '2026-12-29T12:31:06Z'
    from: Later
    status: Draft
  - at: '2026-12-29T12:31:27Z'
    status: To Do
  - at: '2026-12-29T12:31:27Z'
    from: To Do
    status: Draft
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
dotelm build --target c --as lib makes a .so or .dll with a header, loadable by any C caller, without .NET. It needs a stable way to give and take values, memory the caller can hand back, and a fault that does not end the caller program.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A shared C library is built with a header
- [ ] #2 A C program loads it without .NET
<!-- AC:END -->
