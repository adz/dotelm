---
id: TASK-126
title: Check that a foreign function that says pure is pure
status: In Progress
assignee:
  - X13
created_date: '2026-12-31T03:10:55Z'
updated_date: '2026-12-31T07:59:43Z'
field_updated_at:
  status: '2026-12-31T06:22:14.487Z'
  content: '2026-12-31T03:26:02.945Z'
  assignee: '2026-12-31T07:59:43.355Z'
labels:
  - language
  - net
milestone: m-1
dependencies: []
references:
  - TASK-9
priority: high
ordinal: 2000
workflow_history:
  - at: '2026-12-31T03:10:55Z'
    status: To Do
  - at: '2026-12-31T06:22:14Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A foreign function that says `pure` is trusted, and so is one that gives a `Task` but does its work before the task runs. Proposed, not agreed in detail. Three checks, from cheap to dear:

| Check | Finds | Misses |
|---|---|---|
| Read the compiled .NET code, and follow every call it makes. `Throws.fs` already reads such code to find exceptions | Files, network, clock, chance, console, the computer's language, starting threads, writing to static fields, calls into C | What is reached through reflection, or an object whose class is not known |
| Call it twice with the same values, on a second thread and with another language set, and compare | Answers that depend on something else | Effects that do not change the answer |
| For a `Task`: the same reading of the code, but only of what runs before the task is handed over | Work done too early | As in the first row |

The answer has three values, as in the prover: **pure**, **not pure** with the path of calls that shows it, and **not known**. Not pure is an error. Not known is told, and needs a written reason. A claim is never called proved when a part could not be read.

.NET's own methods need a list: which are pure, and which are not. Everything that is not on it and cannot be read is not known.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Each kind of effect in the first row is refused in a small library, with the path of calls
- [ ] #2 A pure function through reflection is not known, and never pure
- [ ] #3 Every pure function of the packages and examples has an answer
- [ ] #4 Work done before a Task runs is refused
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Agreed on 31 Dec: reading the compiled code comes first, after TASK-122, and is run first on the pure functions of the packages and examples.
<!-- SECTION:NOTES:END -->
