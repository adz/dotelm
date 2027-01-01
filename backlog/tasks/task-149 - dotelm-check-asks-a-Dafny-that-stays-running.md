---
id: TASK-149
title: dotelm check asks a Dafny that stays running
status: To Do
assignee: []
created_date: '2027-01-01T14:03:34Z'
updated_date: '2027-01-01T14:03:57Z'
field_updated_at:
  content: '2027-01-01T14:03:57.706Z'
labels:
  - prover
milestone: m-3
dependencies:
  - TASK-148
documentation:
  - dev-docs/prover.md
  - dev-docs/protocol.md
priority: high
type: feature
ordinal: 145000
workflow_history:
  - at: '2027-01-01T14:03:35Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Most of the time that Dafny takes is .NET starting. Measured on the duplicates example with 4 cores, and no answers remembered:

- As it is installed: 2.4 s
- Compiled ahead of time (ReadyToRun): 1.25 s
- In a process that stays running, everything again: 0.6 s
- The same, one function sent with only what it uses: about 55 ms, and 150 ms for one run in ten

The present prover takes about 0.75 s for the same example. z3 alone needs about 8 ms for a typical question. Most of the rest is Dafny reading its own 1,700 lines of basic rules for each question, which only a change to Dafny itself would avoid.

Dafny adds about 46 MB unpacked. z3 stays: Dafny uses it too. `Proving.Known` already keeps the answers of z3 by a hash of the question, and this is the same for Dafny, so that a slow proof of a library runs once.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Rules that the quick prover leaves open are asked of Dafny, which stays running between checks
- [ ] #2 After an edit, only the functions that the change can reach are asked again
- [ ] #3 Answers are kept by a hash of what Dafny was given, its version and that of z3, and an answer that ran out of time is not kept
- [ ] #4 A package can carry the answers for its own rules, and they count only when the hash agrees
- [ ] #5 A refused rule is told in terms of the Elm source, and an example that fails has run in compiled code
- [ ] #6 Steps of the prover are deleted where Dafny proves the same rules as fast, with the scores and false rules checked each time
- [ ] #7 The release holds Dafny compiled ahead of time for each system that it supports, with its licence in THIRD_PARTY_NOTICES.md
<!-- AC:END -->
