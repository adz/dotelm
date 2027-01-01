---
id: TASK-78
title: A full check of the repository under 5 minutes
status: In Progress
assignee:
  - Duo
created_date: '2026-12-29T12:04:31Z'
updated_date: '2027-01-01T10:07:12Z'
field_updated_at:
  status: '2026-12-31T13:00:30.812Z'
  assignee: '2026-12-31T07:59:48.039Z'
  content: '2027-01-01T10:07:12.247Z'
labels:
  - tests
milestone: m-9
dependencies:
  - TASK-75
  - TASK-76
priority: medium
ordinal: 78000
workflow_history:
  - at: '2026-12-29T12:04:31Z'
    status: To Do
  - at: '2026-12-31T13:00:30Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A full check of this repository under 5 minutes, and an everyday one under 1.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A full check runs under 5 minutes
- [ ] #2 An everyday check runs under 1 minute
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
On a machine with 4 cores all tests went from 11 m 34 s to 8 m 33 s on 31 December, and the check after a change of two lines in Uses.fs from 3 m 15 s to 1 m 3 s. There the full check stays over 5 minutes, as every core is busy nearly all the time. The full check took 5 m 24 s on the owner's computer before this work. What is left is to time `mise run check` and `mise run affected` there.
<!-- SECTION:NOTES:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-31T13:00:30Z

> May the prover compute the facts of a project once instead of for every goal? contextForCases in Proof/CaseSolving.elm goes through all definitions each time, so 44 modules take 6.5 s and 87 take 19 s. Recommended: yes, but after scripts/scores.sh has been run on the present prover, so that the scores before and after can be compared. No answer should change, only the time.

### Q2

Asked 2027-01-01T10:07:12Z

> Should dotelm check stop keeping an answer when z3 ran out of time in it? On a busy computer one rule of packages/control came out as tested but not proved, and every later check said so again until the program changed. Recommended: yes, as a task of its own. Answers of z3 that ran out of time are already not kept, only the words of the whole check are.
<!-- SECTION:QUESTIONS:END -->
