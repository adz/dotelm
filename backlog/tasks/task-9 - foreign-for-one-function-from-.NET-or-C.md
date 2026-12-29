---
id: TASK-9
title: foreign for one function from .NET or C
status: To Do
assignee: []
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-29T12:25:33Z'
field_updated_at:
  content: '2026-12-29T12:25:33.133Z'
labels:
  - language
  - native
  - owner-decides
milestone: m-1
dependencies: []
priority: high
ordinal: 9000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Add foreign for one function from .NET or C. The compiler compares the declared type with the type .NET itself has. The first use is reading files through Axial. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 One .NET function is called through foreign
- [ ] #3 The compiler checks the declared type against the type .NET has
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:33Z

> May foreign stand before a single function, with its type compared with the one in .NET? The first use is reading a file through Axial. Recommended: yes. It replaces the separate foreign modules.
<!-- SECTION:QUESTIONS:END -->
