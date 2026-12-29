---
id: DRAFT-19
title: Prove number ranges and drop overflow checks
status: Draft
assignee: []
created_date: '2026-12-29T12:04:30Z'
updated_date: '2026-12-29T12:27:55Z'
field_updated_at:
  status: '2026-12-29T12:27:55.632Z'
  content: '2026-12-29T12:27:55.632Z'
labels:
  - compiler
  - prover
milestone: m-8
dependencies: []
priority: medium
ordinal: 71000
workflow_history:
  - at: '2026-12-29T12:04:30Z'
    status: To Do
  - at: '2026-12-29T12:27:55Z'
    from: To Do
    status: Later
  - at: '2026-12-29T12:31:07Z'
    from: Later
    status: Draft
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
