---
id: TASK-125
title: Run the public Elm test suite against dotelm
status: Done
assignee:
  - Duo
created_date: '2026-12-31T00:22:34Z'
updated_date: '2027-01-02T10:41:08Z'
field_updated_at:
  status: '2027-01-02T10:41:08.055Z'
  assignee: '2027-01-02T10:09:44.954Z'
  content: '2027-01-02T10:41:08.055Z'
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
  - at: '2027-01-02T10:41:08Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A command that runs the 1,547 programs of the [Elm test suite](https://github.com/eco-lang/elm-test-suite) through dotelm and compares the outcome with a list of the differences that are known, each with its reason. A trial took 6 minutes with three programs at once. It built each program as a .NET assembly with a small `main` of its own, because most programs print while an `Html` value is worked out.

The suite is not copied into this repository: its commit is pinned, as with other downloads.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A new difference fails, and so does a listed one that no longer differs
- [x] #2 Programs with ports run too, or are counted by themselves
- [x] #3 It runs before a release
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
`mise run elm-suite` runs the 1,547 programs (suite of 4 December 2026, 740bcf6) and compares them with `tools/ElmSuite/differences.txt`. A new difference fails, and so does one that became another or is gone.

On 2 January: 1,422 programs do what the suite expects. 55 are counted by themselves, as they need a host: 47 ports, 5 elm/browser and 3 flags. 70 differ, under 17 reasons. Most are as in Elm 0.19.1 or in docs/. One is open: 100,000 `Cmd.batch` inside one another end the process, though docs/language.md says that deep recursion must not.

It takes 9 minutes on 4 cores, so it is not in the everyday checks. A release runs it with the package for Linux, and publishing waits for that. That job has not run on GitHub yet.
<!-- SECTION:FINAL_SUMMARY:END -->
