---
id: TASK-116
title: A function that calls itself keeps the rule of the items
status: In Progress
assignee: []
created_date: '2026-12-29T14:12:43Z'
updated_date: '2026-12-31T05:33:33Z'
field_updated_at:
  content: '2026-12-31T03:17:32.719Z'
  status: '2026-12-31T05:33:33.436Z'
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
- [ ] #1 all items = together items is proved
- [ ] #2 together with Line in its signature is proved
- [ ] #3 A function that makes an item of its own, or gives another argument, stays refused
<!-- AC:END -->
