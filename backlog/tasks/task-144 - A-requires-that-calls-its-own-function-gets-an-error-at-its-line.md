---
id: TASK-144
title: A requires that calls its own function gets an error at its line
status: To Do
assignee: []
created_date: '2027-01-01T13:11:56Z'
labels:
  - prover
dependencies: []
priority: medium
type: bug
ordinal: 140000
workflow_history:
  - at: '2027-01-01T13:11:56Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A `requires` that calls the function it stands in stops the prover itself. `dotelm prove` and `dotelm check` then end with F007 at a line of the prover's own source, and nothing else in the project gets an answer. Nothing in the message names the function that has to change.

```elm
module Own exposing (own)


own : List Int -> Bool
own values =
    requires own values
    ensures result
    case values of
        [] ->
            True

        _ :: later ->
            own later
```

`src/Proof/Opened/Evaluate.elm:762:5: F007: expected calls that end; found calls nested beyond the limit.`

With `requires own values || True` it is the same. Without the `requires` the rule is proved. Such a `requires` cannot be checked, because checking it is a call that has to be checked first. A `requires` that gets back to its function through another function does not stop the prover: its rules are told as tested and not proved (Q004).
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The program above gets an error at its requires that names the function and says why it cannot be checked
- [ ] #2 The other rules of the project still get their answers
- [ ] #3 A requires that calls another function works as before, also when that one calls itself or the first function
<!-- AC:END -->
