---
id: TASK-120
title: A fault in a constant part of one function stops every function
status: To Do
assignee: []
created_date: '2026-12-30T22:42:00Z'
labels:
  - compiler
dependencies: []
priority: high
ordinal: 120000
workflow_history:
  - at: '2026-12-30T22:42:00Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A web server on .NET with dotelm 0.2.0, two pages, `quick` and `fault`. In `fault _ = Web.text (String.fromInt (deeper 1))`, where `deeper` never ends, `deeper 1` does not depend on the request. After that every page answers with status 500, `quick` too, and the error output names `Main.deeper` for each request. When `deeper` gets a number from the request, only that page fails, as it should. The likely cause, not confirmed: the constant part is moved out of the function and worked out once for the whole program.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A test has a function that fails in a constant part, calls another function first and afterwards, and was seen failing
- [ ] #2 Only the function that needs the constant part fails, for .NET, ahead of time and C
- [ ] #3 Constant parts that cannot fail are still worked out once
<!-- AC:END -->
