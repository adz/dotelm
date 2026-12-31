---
id: TASK-129
title: Json deriving for a type with a rule that holds a recursive one with rules
status: Done
assignee:
  - Duo
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T07:59:49Z'
field_updated_at:
  status: '2026-12-31T07:39:22.789Z'
  content: '2026-12-31T07:39:22.789Z'
  assignee: '2026-12-31T07:59:49.572Z'
labels:
  - json
  - prover
milestone: m-0
dependencies: []
references:
  - TASK-3
priority: high
ordinal: 128000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
  - at: '2026-12-31T07:18:31Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T07:39:22Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Json derives code for a type with a rule that holds one which both contains itself and has a rule inside, and dotelm check refuses it. The code is right, but the prover only follows such data to a small depth. It needs induction over the type: what the inner reader gives keeps the rule.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 dotelm check accepts the derived reader of such a type
- [x] #2 dotelm check accepts the derived writer of such a type
- [x] #3 A reader that breaks the rule only deep inside the data is refused
- [x] #4 docs/deriving.md no longer names this as refused
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Json is proved in both directions for a type with a rule that holds one which contains itself, at any depth: `Split Int Payment`, a tree with a list of trees, a chain, `Maybe` and `Dict` of the type itself, and a type with a rule around such a type with a rule.

- Most of it came with TASK-116 and TASK-128. A rule of several parts is asked part by part for the items of a list, which was what the writers needed.
- A step by hand around a derived reader is proved too, such as `Decode.map (Split 2) paymentFromJson`. The question about the made value goes to the proof that opens calls when its data has no limit in size.
- What a function such as `Split 2` or `\payment -> case payment of ..` needs of its argument is asked of the reader beside it.

13 wrong programs in `Deep.elm` stay refused, six of which go wrong only more than 60 steps down. 10 right ones are proved.
<!-- SECTION:FINAL_SUMMARY:END -->
