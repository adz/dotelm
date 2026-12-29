---
id: TASK-2
title: Derived Decoder and Task keep the rule of a type
status: To Do
assignee: []
created_date: '2026-12-29T12:04:22Z'
labels:
  - json
  - prover
milestone: m-0
dependencies:
  - TASK-1
priority: high
ordinal: 2000
workflow_history:
  - at: '2026-12-29T12:04:22Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A derived Decoder Line or Task e Line must keep the rule of Line. Today a value that breaks the rule is only warned; it must be refused.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A derived decoder refuses a value that breaks the invariant instead of warning
- [ ] #2 A derived task refuses it too
- [ ] #3 A test covers both
<!-- AC:END -->
