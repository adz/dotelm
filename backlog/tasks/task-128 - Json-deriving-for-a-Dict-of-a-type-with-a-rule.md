---
id: TASK-128
title: Json deriving for a Dict of a type with a rule
status: Done
assignee:
  - Duo
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T07:59:49Z'
field_updated_at:
  status: '2026-12-31T06:39:54.641Z'
  content: '2026-12-31T06:39:54.641Z'
  assignee: '2026-12-31T07:59:49.401Z'
labels:
  - json
  - prover
milestone: m-0
dependencies:
  - TASK-116
references:
  - TASK-3
priority: high
ordinal: 127000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
  - at: '2026-12-31T06:02:57Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T06:39:54Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Json derives code for a type that holds a Dict of a type with a rule, and dotelm check refuses both the reader and the writer. The code is right: the prover does not know that what comes out of a Dict was put in. The function Dict.fromList is Elm, so TASK-116 may give it that. The function keyValuePairs of elm/json is not, and needs a promise of its own.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 dotelm check accepts the derived reader of a type that holds a Dict of a type with a rule
- [x] #2 dotelm check accepts the derived writer of such a type
- [x] #3 A reader that puts a value which breaks the rule into the Dict is refused
- [x] #4 docs/deriving.md no longer names this as refused
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Json for a type that holds a `Dict` of a type with a rule is proved in both directions, with any number of values. That goes for a type with a rule of its own around the `Dict` too, a `Dict` in a `Dict`, and lists or `Maybe` in it.

- The proof that opens calls now goes into `Dict` and `Set`, as they are written in Elm. Their `==` is left out, because two that are equal can be built differently.
- `Dict.map`, `Dict.foldr` and their like ask the function only about the values in the `Dict`, as was so for a list.
- No promise was needed for `keyValuePairs`: its type already says it.

29 wrong programs in `Keyed.elm` stay refused. Code by hand is still tested and not proved with `Dict.get` and `Dict.insert`, and when `Dict.map` makes the values right itself.
<!-- SECTION:FINAL_SUMMARY:END -->
