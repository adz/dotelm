---
id: TASK-15
title: A direct .NET result is untrusted input
status: Done
assignee: []
created_date: '2026-12-29T12:04:24Z'
updated_date: '2026-12-29T22:01:05Z'
field_updated_at:
  status: '2026-12-29T22:01:05.832Z'
  labels: '2026-12-29T12:54:47.685Z'
  content: '2026-12-29T22:01:05.832Z'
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
  - at: '2026-12-29T13:23:47Z'
    from: In Progress
    status: To Do
  - at: '2026-12-29T14:28:03Z'
    checked: {ac: [2, 4]}
  - at: '2026-12-29T21:18:03Z'
    from: To Do
    status: In Progress
  - at: '2026-12-29T22:01:05Z'
    from: In Progress
    status: Done
    checked: {ac: [3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A direct (non-Task) .NET function result is marked NOT CHECKED and still accepted. The owner decides whether this stays.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [x] #2 The behaviour matches the decision
- [x] #3 A rule that depends on such a result is refused, with a value that breaks it, and passes after the value is tested
- [x] #4 docs/dotnet.md says so, and NOT CHECKED is gone for this case
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Nothing is built. Plan: a function from .NET gives any value of its type (evaluateExternal in Proof/Translate.elm); where Reaching.reached stops at one, prove without running; refuse with the name of the function. A proof does not cover an exception that .NET throws.

Published: a function written in .NET without a Task gives any value of its type, another one each time. A rule that rests on it is refused with the function's name, and proved once the program tests the value. When the function is given a function, the rule stays open. Still missing: the refusal does not show a value that breaks the rule.
<!-- SECTION:NOTES:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
What a function written in .NET gives without a Task is any value of its type. A rule that rests on it is refused with the function, its arguments and a value that breaks the rule, and proved once the program tests the value.
<!-- SECTION:FINAL_SUMMARY:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:33Z

> When Elm calls a .NET function that is no Task, its result is told as NOT CHECKED, and the check still ends in OK. Is that right? Recommended: no. The result is tested where it comes in, as with values that .NET hands in.

Answered 2026-12-29T12:54:47Z

> What comes from .NET is untrusted input, also without a Task. The prover takes it as any value of its type, so a rule that depends on it is refused until the code tests the value. No test is added while the program runs.
<!-- SECTION:QUESTIONS:END -->
