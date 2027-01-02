---
id: TASK-125
title: Run the public Elm test suite against dotelm
status: In Progress
assignee:
  - Duo
created_date: '2026-12-31T00:22:34Z'
updated_date: '2027-01-02T10:09:44Z'
field_updated_at:
  content: '2026-12-31T03:17:33.372Z'
  status: '2027-01-02T10:09:44.954Z'
  assignee: '2027-01-02T10:09:44.954Z'
labels:
  - tests
  - elm
milestone: m-9
dependencies: []
references:
  - TASK-79
priority: medium
ordinal: 125000
workflow_history:
  - at: '2026-12-31T00:22:34Z'
    status: To Do
  - at: '2027-01-02T10:09:44Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A command that runs the 1,547 programs of the [Elm test suite](https://github.com/eco-lang/elm-test-suite) through dotelm and compares the outcome with a list of the differences that are known, each with its reason. A trial took 6 minutes with three programs at once. It built each program as a .NET assembly with a small `main` of its own, because most programs print while an `Html` value is worked out.

The suite is not copied into this repository: its commit is pinned, as with other downloads.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A new difference fails, and so does a listed one that no longer differs
- [ ] #2 Programs with ports run too, or are counted by themselves
- [ ] #3 It runs before a release
<!-- AC:END -->
