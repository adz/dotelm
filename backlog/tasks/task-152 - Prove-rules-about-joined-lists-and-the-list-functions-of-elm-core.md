---
id: TASK-152
title: Prove rules about joined lists and the list functions of elm/core
status: In Progress
assignee:
  - Duo
created_date: '2027-01-02T09:59:01Z'
labels:
  - prover
milestone: m-3
dependencies: []
documentation:
  - dev-docs/prover.md
priority: high
type: feature
ordinal: 148000
workflow_history:
  - at: '2027-01-02T09:59:01Z'
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Opening calls, which proves most rules, knows nothing of `++` between lists, so a rule with it is never proved. It also reads `List.foldr`, `List.map`, `List.filter` and `List.take` as elm/core has them: four items at a time and with a counter, for speed. No proof by induction goes through that.

Of 19 usual rules about lists, such as that `List.map` of two joined lists is the two results joined, 3 are proved. In a trial with `++` known and the plain definition of those functions, 17 were. The list of rules is modelled on the lemmas of Dafny's standard library, which proves them from the same plain definitions.

What the prover reads in place of elm/core's code has to mean the same, or a proof says nothing about the program.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A rule with `++` between lists is proved, and `++` between texts stays unknown
- [ ] #2 Rules through `List.map`, `List.filter`, `List.foldr`, `List.append` and `List.take` are proved, and at least 17 of the 19 rules
- [ ] #3 A test shows that each plain definition gives what elm/core's gives, in compiled code
- [ ] #4 Wrong versions of the 19 rules are refused
- [ ] #5 No answer about the repository's own rules gets worse
<!-- AC:END -->
