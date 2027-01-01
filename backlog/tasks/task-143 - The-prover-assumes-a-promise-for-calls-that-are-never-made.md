---
id: TASK-143
title: The prover assumes a promise for calls that are never made
status: Done
assignee:
  - Duo
created_date: '2026-12-31T14:28:37Z'
updated_date: '2027-01-01T09:48:52Z'
field_updated_at:
  status: '2027-01-01T09:41:25.162Z'
  content: '2027-01-01T09:48:52.658Z'
labels:
  - prover
dependencies: []
priority: high
type: bug
ordinal: 139000
workflow_history:
  - at: '2026-12-31T14:28:37Z'
    status: In Progress
  - at: '2027-01-01T09:41:25Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A function that calls itself can promise False, and dotelm says it is proved. While a promise is proved by opening calls, it may be assumed for the calls that the function makes on a part of its argument. The prover assumed it for these calls without the tests on the way to them, so also where there is no such part: for an empty list, the promise was assumed of a rest that does not exist. When the promise can hold for nothing at all, that is a contradiction, and everything follows from it. So a proved answer could be wrong for functions that call themselves. Rules of other kinds use the way that has these tests already.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Rules that are false and were proved this way are tests: with a list, a tree, a call behind a test, behind && and ||, in a let, in a lambda and in a function that is written out in place
- [x] #2 The promise is assumed only where the call is made
- [x] #3 Every rule of the examples and libraries has the same answer as before, or the change is named here
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
While a promise is proved by opening calls, it is now assumed for a call on a part only together with the tests on the way to that call (smallerWhen). Before, 17 false promises written by hand were proved, and 53 of 360 made at random; now none of them, nor of 2,800 more. Functions that call each other, count down or fold were not affected. No rule of the examples, packages, templates and fixtures has another answer than before, so none of them rested on it. Version 0.2.0 has the same code, and so the same fault.
<!-- SECTION:FINAL_SUMMARY:END -->
