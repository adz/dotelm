---
id: TASK-140
title: An example that finds a duplicate, after a talk about Dafny
status: Done
assignee:
  - Duo
created_date: '2026-12-31T13:39:31Z'
updated_date: '2026-12-31T14:21:00Z'
field_updated_at:
  content: '2026-12-31T14:21:00.008Z'
  status: '2026-12-31T14:21:00.008Z'
labels:
  - prover
dependencies: []
priority: high
type: docs
ordinal: 136000
workflow_history:
  - at: '2026-12-31T13:39:31Z'
    status: In Progress
  - at: '2026-12-31T14:21:00Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
At FP-Syd in December 2026 a talk proved a small program in Dafny step by step: does a list hold the same value twice? First by looking for each value among those before it, then faster for small numbers with a table of positions, then the pigeonhole principle. The same three steps as a dotelm example let people who know Dafny compare the two, and show what the prover does with recursion where Dafny has loops and invariants. The rules have to say the same as in the talk: true exactly when two positions hold the same value. The example says of each rule whether it is proved or only tested, and what is missing in the prover becomes a task.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 examples/duplicates has the simple version, the faster one for small numbers and the pigeonhole principle, each with its rules
- [x] #2 Its README says what is proved, what is only tested and why, and what dotelm says when the bound is wrong, and it names the talk and Dafny
- [x] #3 A test fails when an answer about the example changes, and when the wrong bound is accepted
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
examples/duplicates: a search for any numbers, a faster one for numbers below 65536 and the pigeonhole principle. All 81 rules are proved, for lists of any length; positions are given for lists no longer than an Int. A test keeps them proved and refuses two mistakes, one of them the wrong bound.
<!-- SECTION:FINAL_SUMMARY:END -->
