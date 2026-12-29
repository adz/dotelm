---
id: TASK-12
title: Memory given back per scan in native programs
status: To Do
assignee: []
created_date: '2026-12-29T12:04:24Z'
updated_date: '2026-12-29T12:25:35Z'
field_updated_at:
  content: '2026-12-29T12:25:35.562Z'
labels:
  - native
  - language
  - owner-decides
milestone: m-1
dependencies: []
priority: medium
ordinal: 12000
workflow_history:
  - at: '2026-12-29T12:04:24Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A native program with a fixed rhythm, such as a control loop, gets one block of memory for a scan, which is given back whole at its end. Then nothing is cleaned up at a moment that nobody chose. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 A long-running native program gives memory back per scan
- [ ] #3 The speed is measured
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:33Z

> May a program say Memory.within 65536 (\_ -> decide inputs state), so that all memory of a scan is given back at its end? Recommended: yes, for native programs only.
<!-- SECTION:QUESTIONS:END -->
