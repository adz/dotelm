---
id: TASK-116
title: A function that calls itself keeps the rule of the items
status: Done
assignee:
  - Duo
created_date: '2026-12-29T14:12:43Z'
updated_date: '2026-12-31T07:59:49Z'
field_updated_at:
  status: '2026-12-31T06:02:45.315Z'
  content: '2026-12-31T06:02:45.315Z'
  assignee: '2026-12-31T07:59:49.059Z'
labels: []
milestone: m-3
dependencies: []
priority: medium
ordinal: 116000
workflow_history:
  - at: '2026-12-29T14:12:44Z'
    status: To Do
  - at: '2026-12-31T05:33:33Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T06:02:45Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
`together : List (Result String a) -> Result String (List a)` can only give items that it was given. `all items = together items`, with `all : List (Result String Line) -> Result String (List Line)`, is still tested and not proved.

Two reasons were found:

- For a function of any type, nothing says that what comes out was in the arguments. It follows from the type when nothing in the function is written in .NET. A way: for each such call add the promise "when the rule holds in the arguments, it holds in the result".
- With `Line` written in the signature of `together` it is not proved either. The condition on `List (Result String Line)` has to be shown not to fault, and that is proved for lists of up to 3 items only.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 all items = together items is proved
- [x] #2 together with Line in its signature is proved
- [x] #3 A function that makes an item of its own, or gives another argument, stays refused
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
Both are proved: `all items = together items`, and `together` with `Line` in its signature. No promise about functions of any type was needed. The proof that opens the calls had three gaps:

- A function that is written in place, such as the rule inside `List.all`, had no name there. What it is made of is its name now.
- What the definition itself requires was not opened, only what it calls.
- What a call requires, and that a `requires` never faults, was only tested. Both are asked in that proof too.

13 wrong programs in `Together.elm` stay refused, such as one that makes an item of its own and one that gives another argument. Still tested and not proved, though right: a call that passes the same function for two arguments and swaps them on the way.
<!-- SECTION:FINAL_SUMMARY:END -->
