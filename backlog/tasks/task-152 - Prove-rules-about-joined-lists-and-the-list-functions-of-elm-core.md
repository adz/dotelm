---
id: TASK-152
title: Prove rules about joined lists and the list functions of elm/core
status: Done
assignee:
  - Duo
created_date: '2027-01-02T09:59:01Z'
updated_date: '2027-01-02T10:33:32Z'
field_updated_at:
  status: '2027-01-02T10:33:32.297Z'
  content: '2027-01-02T10:33:32.297Z'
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
  - at: '2027-01-02T10:33:32Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4, 5]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Opening calls, which proves most rules, knows nothing of `++` between lists, so a rule with it is never proved. It also reads `List.foldr`, `List.map`, `List.filter` and `List.take` as elm/core has them: four items at a time and with a counter, for speed. No proof by induction goes through that.

Of 19 usual rules about lists, such as that `List.map` of two joined lists is the two results joined, 3 are proved. In a trial with `++` known and the plain definition of those functions, 17 were. The list of rules is modelled on the lemmas of Dafny's standard library, which proves them from the same plain definitions.

What the prover reads in place of elm/core's code has to mean the same, or a proof says nothing about the program.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A rule with `++` between lists is proved, and `++` between texts stays unknown
- [x] #2 Rules through `List.map`, `List.filter`, `List.foldr`, `List.append` and `List.take` are proved, and at least 17 of the 19 rules
- [x] #3 A test shows that each plain definition gives what elm/core's gives, in compiled code
- [x] #4 Wrong versions of the 19 rules are refused
- [x] #5 No answer about the repository's own rules gets worse
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
The prover reads `List.append`, `List.foldr` and `List.take` from `Proof/Opened/PlainLists.elm`, and `++` between lists as `List.append`. 17 of the 19 rules are proved, up from 3. None of the 240 answers about the repository's own projects changed.

Two rules stay open: a fold over two joined lists, and `List.take` of a `List.take`. Both add or subtract, and nothing tells the prover that this never faults on a list of any length.
<!-- SECTION:FINAL_SUMMARY:END -->
