---
id: TASK-140
title: An example that finds a duplicate, after a talk about Dafny
status: In Progress
assignee:
  - Duo
created_date: '2026-12-31T13:39:31Z'
updated_date: '2026-12-31T13:39:37Z'
field_updated_at:
  content: '2026-12-31T13:39:37.584Z'
labels:
  - prover
dependencies: []
priority: high
type: docs
ordinal: 136000
workflow_history:
  - at: '2026-12-31T13:39:31Z'
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
At FP-Syd in December 2026 a talk proved a small program in Dafny step by step: does a list hold the same value twice? First by looking for each value among those before it, then faster for small numbers with a table of positions, then the pigeonhole principle. The same three steps as a dotelm example let people who know Dafny compare the two, and show what the prover does with recursion where Dafny has loops and invariants. The rules have to say the same as in the talk: true exactly when two positions hold the same value. The example says of each rule whether it is proved or only tested, and what is missing in the prover becomes a task.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 examples/duplicates has the simple version, the faster one for small numbers and the pigeonhole principle, each with its rules
- [ ] #2 Its README says what is proved, what is only tested and why, and what dotelm says when the bound is wrong, and it names the talk and Dafny
- [ ] #3 A test fails when an answer about the example changes, and when the wrong bound is accepted
<!-- AC:END -->
