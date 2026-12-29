---
id: TASK-71
title: Prove number ranges and drop overflow checks
status: To Do
assignee: []
created_date: '2026-12-29T12:04:30Z'
labels:
  - compiler
  - prover
milestone: m-8
dependencies: []
priority: low
ordinal: 71000
workflow_history:
  - at: '2026-12-29T12:04:30Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Prove number ranges, then leave out overflow checks and store small numbers in fewer bytes.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Number ranges are proved
- [ ] #2 Overflow checks are left out where proved, and small numbers use fewer bytes
<!-- AC:END -->
