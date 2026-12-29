---
id: TASK-2
title: Derived Decoder and Task keep the rule of a type
status: In Progress
assignee: []
created_date: '2026-12-29T12:04:22Z'
updated_date: '2026-12-29T21:18:03Z'
field_updated_at:
  content: '2026-12-29T12:10:57.171Z'
  status: '2026-12-29T21:18:03.497Z'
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
  - at: '2026-12-29T21:18:03Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A signature with Decoder Line or Task e Line has to mean that only right lines come out. Where one is made that is checked, so Decode.map2 Line string int is refused with an example. Where one is used, the prover can then rely on it. The owner has agreed: a rule is never left out without saying so.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A derived decoder refuses a value that breaks the invariant instead of warning
- [ ] #2 A derived task refuses it too
- [ ] #3 A test covers both
<!-- AC:END -->
