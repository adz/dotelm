---
id: TASK-153
title: Many batches inside one another do not end the process
status: To Do
assignee: []
created_date: '2027-01-02T11:26:05Z'
labels:
  - runtime
  - elm
milestone: m-1
dependencies: []
references:
  - TASK-125
priority: medium
type: bug
ordinal: 149000
workflow_history:
  - at: '2027-01-02T11:26:05Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A `Cmd.batch` whose list holds another `Cmd.batch`, 100,000 deep, ends the process with a stack overflow and exit code 134. `Sub.batch` does the same. 30,000 batches work. Elm programs make such a command when they add to it in a loop: `batch [ commands, one ]`.

[language.md](../../docs/language.md) says that deep recursion must not end the process. This one does, without a message about the Elm code, and nothing can catch it. `Several.Gather` in `src/DotElm.Core/Programs.cs` calls itself for each batch. `Mapped.Gather` has the same shape for `Cmd.map`, which came through 100,000 and would end at some greater depth.

The program of the Elm test suite is `elm-core/CoreIssue1123NestedCmdBatchStackOverflowTest`. Elm 0.19.1 fails it too.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 100,000 batches inside one another give their message, for commands and for subscriptions
- [ ] #2 Commands still begin in the order that they have now
- [ ] #3 The program of the Elm test suite passes and is off the list in tools/ElmSuite/differences.txt
<!-- AC:END -->
