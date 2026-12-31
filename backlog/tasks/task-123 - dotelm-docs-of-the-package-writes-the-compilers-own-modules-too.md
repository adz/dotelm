---
id: TASK-123
title: dotelm docs of the package writes the compiler's own modules too
status: To Do
assignee: []
created_date: '2026-12-30T22:59:31Z'
updated_date: '2026-12-31T03:17:33Z'
field_updated_at:
  content: '2026-12-31T03:17:33.286Z'
labels:
  - docs
milestone: m-12
dependencies: []
priority: low
ordinal: 123000
workflow_history:
  - at: '2026-12-30T22:59:31Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The packaged dotelm 0.2.0, run as `dotelm docs --out DIR`, also writes pages for modules of the compiler itself, such as `Inlining` and `Proof.Terms`, and folders `installed` and `new`. From the source it writes only the libraries, as in `docs/library`.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The package writes the same pages as docs/library
<!-- AC:END -->
