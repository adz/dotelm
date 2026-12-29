---
id: TASK-7
title: Schema library uses the derived code for types known while compiling
status: To Do
assignee: []
created_date: '2026-12-29T12:04:23Z'
labels:
  - json
milestone: m-0
dependencies:
  - TASK-4
priority: medium
ordinal: 7000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The Schema library writes a schema by hand today and reads JSON 3.8 times slower. Use the derived code for types known while compiling, as dev-docs/schema.md describes.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The Schema library uses the derived code for a type known while compiling
- [ ] #2 Reading with it is faster than the hand-written schema
<!-- AC:END -->
