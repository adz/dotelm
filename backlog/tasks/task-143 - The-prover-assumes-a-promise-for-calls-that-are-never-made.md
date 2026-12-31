---
id: TASK-143
title: The prover assumes a promise for calls that are never made
status: In Progress
assignee:
  - Duo
created_date: '2026-12-31T14:28:37Z'
labels:
  - prover
dependencies: []
priority: high
type: bug
ordinal: 139000
workflow_history:
  - at: '2026-12-31T14:28:37Z'
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A function that calls itself can promise False, and dotelm says it is proved. While a promise is proved by opening calls, it may be assumed for the calls that the function makes on a part of its argument. The prover assumed it for these calls without the tests on the way to them, so also where there is no such part: for an empty list, the promise was assumed of a rest that does not exist. When the promise can hold for nothing at all, that is a contradiction, and everything follows from it. So a proved answer could be wrong for functions that call themselves. Rules of other kinds use the way that has these tests already.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Rules that are false and were proved this way are tests: with a list, a tree, a call behind a test, behind && and ||, in a let, in a lambda and in a function that is written out in place
- [ ] #2 The promise is assumed only where the call is made
- [ ] #3 Every rule of the examples and libraries has the same answer as before, or the change is named here
<!-- AC:END -->
