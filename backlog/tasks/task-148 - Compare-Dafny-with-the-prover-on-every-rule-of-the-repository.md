---
id: TASK-148
title: Compare Dafny with the prover on every rule of the repository
status: In Progress
assignee:
  - Duo
created_date: '2027-01-01T14:03:34Z'
updated_date: '2027-01-02T11:20:36Z'
field_updated_at:
  status: '2027-01-02T11:20:36.050Z'
  assignee: '2027-01-02T11:20:36.050Z'
labels:
  - prover
milestone: m-3
dependencies:
  - TASK-147
references:
  - tests/expected-scores.txt
documentation:
  - dev-docs/prover.md
priority: high
type: spike
ordinal: 144000
workflow_history:
  - at: '2027-01-01T14:03:34Z'
    status: To Do
  - at: '2027-01-02T11:20:36Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
One example says little about the rest. Before `dotelm check` depends on Dafny, it has to be known which rules it proves, which it does not, and how long it takes on more than one small program.

In the trial by hand, sums, folds and functions joined with `>>` were proved with no help (TASK-24 and TASK-28), and a rule about a search tree needed two lemmas (TASK-26). The sums were proved for whole numbers without a limit, and in 64 bits a sum can overflow.

If fewer than three rules in four pass, find out which parts of the language are missing before going on.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Every rule of the examples, packages, templates and fixtures is tried, and those that cannot be written out are counted by reason
- [ ] #2 No rule that is known to be false is proved
- [ ] #3 The rules that only the present prover proves and those that only Dafny proves are listed, with what each kind would need
- [ ] #4 Times and memory are measured with a Dafny that stays running: everything again, and one changed function
- [ ] #5 It says whether TASK-24, TASK-26 and TASK-28 are answered by Dafny
- [ ] #6 The result is a recommendation that the owner can decide on: go on, or stop and why
<!-- AC:END -->
