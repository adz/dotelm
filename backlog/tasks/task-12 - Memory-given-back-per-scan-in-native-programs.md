---
id: TASK-12
title: Memory given back per scan in native programs
status: To Do
assignee: []
created_date: '2026-12-29T12:04:24Z'
updated_date: '2026-12-29T12:41:38Z'
field_updated_at:
  labels: '2026-12-29T12:41:37.992Z'
  content: '2026-12-29T12:41:38.109Z'
labels:
  - native
  - language
milestone: m-1
dependencies: []
priority: medium
ordinal: 12000
workflow_history:
  - at: '2026-12-29T12:04:24Z'
    status: To Do
  - at: '2026-12-29T12:41:37Z'
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A native program with a fixed rhythm, such as a control loop, gets one block of memory for a scan, which is given back whole at its end. Then nothing is cleaned up at a moment that nobody chose. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [ ] #2 A long-running native program gives memory back per scan
- [ ] #3 The speed is measured
- [ ] #4 The same line works in a program on .NET, and a measurement says what it is worth there
<!-- AC:END -->

## Comments

<!-- COMMENTS:BEGIN -->
created: 2026-12-29T12:41:38Z

---

On .NET memory can't be given back as one block. What it can do: hold back its clean-up while the function runs, as long as no more than the given bytes are used (GC.TryStartNoGCRegion), and clean up between two scans. That holds for the whole program, so other threads use up the same bytes. To be measured with the heated tank before it is promised.

---
<!-- COMMENTS:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:33Z

> May a program say Memory.within 65536 (\_ -> decide inputs state), so that all memory of a scan is given back at its end? Recommended: yes, for native programs only.

Answered 2026-12-29T12:37:15Z

> Yes but could it be dotnet too?
<!-- SECTION:QUESTIONS:END -->
