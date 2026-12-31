---
id: TASK-126
title: Check that a foreign function that says pure is pure
status: Done
assignee:
  - Duo
created_date: '2026-12-31T03:10:55Z'
updated_date: '2026-12-31T13:12:30Z'
field_updated_at:
  status: '2026-12-31T13:12:30.246Z'
  assignee: '2026-12-31T12:24:25.698Z'
  content: '2026-12-31T13:12:30.246Z'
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
  - at: '2026-12-31T13:12:30Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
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
- [x] #1 Each kind of effect in the first row is refused in a small library, with the path of calls
- [x] #2 A pure function through reflection is not known, and never pure
- [x] #3 Every pure function of the packages and examples has an answer
- [x] #4 Work done before a Task runs is refused
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Agreed on 31 Dec: reading the compiled code comes first, after TASK-122, and is run first on the pure functions of the packages and examples. The other two rows of the table are not built: calling a function twice, and a sweep with another language set.

- The rule: the code inside .NET and dotelm can prove that a function is pure, and never that it is not. Only the list in `PurityEffects.fs`, the code of the library, and writes to data of the caller or to static state accuse.
- What a function makes and does not run, such as a lambda in a list or the equality of a value, is not known when it would have an effect. An object that can change afterwards is not known either.
- In a library written by hand, an effect outside a `Task` and an effect before a `Task` runs are errors.
- About 260 samples were tried by hand, in C# and F#. Those that decided something are tests, in `PurityTests.fs` and `PuritySamples.fs`.
- A static array or dictionary that is only read, regular expressions, and most of FSharp.Core are not known, so they give a warning.
<!-- SECTION:NOTES:END -->
