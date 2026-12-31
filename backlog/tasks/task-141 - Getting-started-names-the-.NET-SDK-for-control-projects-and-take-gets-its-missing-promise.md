---
id: TASK-141
title: >-
  Getting started names the .NET SDK for control projects, and take gets its
  missing promise
status: Done
assignee:
  - Duo
created_date: '2026-12-31T13:47:35Z'
updated_date: '2026-12-31T13:54:00Z'
field_updated_at:
  status: '2026-12-31T13:54:00.238Z'
  content: '2026-12-31T13:54:00.238Z'
labels:
  - tools
dependencies: []
priority: high
type: docs
ordinal: 137000
workflow_history:
  - at: '2026-12-31T13:47:35Z'
    status: In Progress
  - at: '2026-12-31T13:54:00Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Found by following the documents as a newcomer, with the release 0.2.0 and only the ASP.NET Core runtime.

- Getting started says that checking, proving, testing and running Elm needs nothing but the runtime. A control project has .NET code of its own in `plant/`, so there the first command stops and asks for the SDK.
- The contract of `take` in the README and in getting started lets `( 0, onShelf )` pass, a function that never takes anything. `dotelm check` says so for the README's version.

The owner agreed to both.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Getting started says for each command whether a project with .NET code of its own needs the SDK, as tried with only the runtime
- [x] #2 take promises taken == min wanted onShelf in the README and at the end of getting started, and the output shown beside it is what dotelm prints
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Getting started, the page of control programs and the README say that a project with .NET code of its own needs the .NET SDK, and getting started says for which commands. Tried with only the runtime: install and format do without it, and check, prove, test, mutate, effects, run, build and docs stop until that code has been built once. take promises min wanted onShelf in the README and at the end of getting started, which also shows that finding no missing rule is no proof that there is none.
<!-- SECTION:FINAL_SUMMARY:END -->
