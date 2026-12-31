---
id: TASK-126
title: Check that a foreign function that says pure is pure
status: In Progress
assignee:
  - Duo
created_date: '2026-12-31T03:10:55Z'
updated_date: '2026-12-31T12:24:25Z'
field_updated_at:
  status: '2026-12-31T06:22:14.487Z'
  assignee: '2026-12-31T12:24:25.698Z'
  content: '2026-12-31T12:24:25.698Z'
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

Handed to Duo on 31 Dec, with TASK-9. The code is on the branch `feature/foreign-one-function`, commits 5ede9c3, 7f622a8 and 64bf4bb. It is not reviewed and not on main.

- The first two rounds counted `new Dated()`, handed over as an interface, as pure, and accused 9 of 19 harmless functions. The third round has a test for each of these samples, 38 in all, and they are reported to pass.
- The rule: the code inside .NET can prove that a function is pure, and never that it is not. Only the list in `PurityEffects.fs`, the code of the library and writes to data of the caller or to static state accuse.
- What a function makes and does not run, such as a lambda, is not known when it would have an effect.
- To review: try new samples against it, both lies and harmless functions. The whole suite was not run.
<!-- SECTION:NOTES:END -->
