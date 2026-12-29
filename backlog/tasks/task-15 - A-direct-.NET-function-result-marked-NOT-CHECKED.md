---
id: TASK-15
title: A direct .NET function result marked NOT CHECKED
status: To Do
assignee: []
created_date: '2026-12-29T12:04:24Z'
updated_date: '2026-12-29T12:25:33Z'
field_updated_at:
  content: '2026-12-29T12:25:33.648Z'
labels:
  - native
  - compiler
  - owner-decides
milestone: m-1
dependencies: []
priority: medium
ordinal: 15000
workflow_history:
  - at: '2026-12-29T12:04:24Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A direct (non-Task) .NET function result is marked NOT CHECKED and still accepted. The owner decides whether this stays.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 The behaviour matches the decision
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:33Z

> When Elm calls a .NET function that is no Task, its result is told as NOT CHECKED, and the check still ends in OK. Is that right? Recommended: no. The result is tested where it comes in, as with values that .NET hands in.
<!-- SECTION:QUESTIONS:END -->
