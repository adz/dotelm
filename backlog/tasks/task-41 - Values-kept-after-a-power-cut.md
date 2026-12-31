---
id: TASK-41
title: Values kept after a power cut
status: To Do
assignee: []
created_date: '2026-12-29T12:04:27Z'
updated_date: '2026-12-31T12:30:07Z'
field_updated_at:
  content: '2026-12-31T12:30:07.764Z'
labels:
  - control
  - owner-decides
milestone: m-5
dependencies: []
priority: medium
ordinal: 41000
workflow_history:
  - at: '2026-12-29T12:04:27Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Values kept after a power cut, the first of what control programs still lack beside a PLC. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 A control program keeps its values across a power cut
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-31T12:30:07Z

> Which values are kept over a power cut: the whole state, or a part that the program names? Recommended: a part that it names, a record of its own. It is written safely after each scan in which it changed, and its rules are checked when it is read. When it can't be read, the program starts from its safe starting values and says so.
<!-- SECTION:QUESTIONS:END -->
