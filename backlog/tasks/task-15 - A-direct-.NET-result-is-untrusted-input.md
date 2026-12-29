---
id: TASK-15
title: A direct .NET result is untrusted input
status: In Progress
assignee: []
created_date: '2026-12-29T12:04:24Z'
updated_date: '2026-12-29T13:22:06Z'
field_updated_at:
  labels: '2026-12-29T12:54:47.685Z'
  content: '2026-12-29T12:54:47.685Z'
  status: '2026-12-29T13:22:06.638Z'
labels:
  - native
  - compiler
milestone: m-1
dependencies: []
priority: medium
ordinal: 15000
workflow_history:
  - at: '2026-12-29T12:04:24Z'
    status: To Do
  - at: '2026-12-29T12:54:47Z'
    checked: {ac: [1]}
  - at: '2026-12-29T13:22:06Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A direct (non-Task) .NET function result is marked NOT CHECKED and still accepted. The owner decides whether this stays.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [ ] #2 The behaviour matches the decision
- [ ] #3 A rule that depends on such a result is refused, with a value that breaks it, and passes after the value is tested
- [ ] #4 docs/dotnet.md says so, and NOT CHECKED is gone for this case
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:33Z

> When Elm calls a .NET function that is no Task, its result is told as NOT CHECKED, and the check still ends in OK. Is that right? Recommended: no. The result is tested where it comes in, as with values that .NET hands in.

Answered 2026-12-29T12:54:47Z

> What comes from .NET is untrusted input, also without a Task. The prover takes it as any value of its type, so a rule that depends on it is refused until the code tests the value. No test is added while the program runs.
<!-- SECTION:QUESTIONS:END -->
