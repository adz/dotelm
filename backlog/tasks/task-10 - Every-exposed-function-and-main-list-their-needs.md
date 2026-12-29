---
id: TASK-10
title: Every exposed function and main list their needs
status: In Progress
assignee: []
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-29T12:41:38Z'
field_updated_at:
  labels: '2026-12-29T12:41:37.874Z'
  content: '2026-12-29T12:41:37.874Z'
  status: '2026-12-29T12:41:38.224Z'
labels:
  - language
milestone: m-1
dependencies: []
priority: high
ordinal: 10000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
  - at: '2026-12-29T12:41:37Z'
    checked: {ac: [1]}
  - at: '2026-12-29T12:41:38Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Decide whether every exposed function and main must list their needs. Today a list is checked only when one is written. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [ ] #2 The rule is applied in dotelm check
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:32Z

> Must an exposed function, and main, always list its effects with needs? The compiler works them out for private ones. Recommended: yes, so that a reader sees at the edge of a module what it can touch.

Answered 2026-12-29T12:36:28Z

> Yes
<!-- SECTION:QUESTIONS:END -->
