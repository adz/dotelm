---
id: TASK-1
title: Close the prover gaps with derived elm/json code
status: To Do
assignee: []
created_date: '2026-12-29T12:04:22Z'
updated_date: '2026-12-31T03:17:31Z'
field_updated_at:
  status: '2026-12-29T13:23:47.582Z'
  content: '2026-12-31T03:17:31.357Z'
labels:
  - prover
  - json
milestone: m-0
dependencies:
  - TASK-116
priority: high
ordinal: 7000
workflow_history:
  - at: '2026-12-29T12:04:22Z'
    status: In Progress
  - at: '2026-12-29T13:23:47Z'
    from: In Progress
    status: To Do
  - at: '2026-12-29T14:27:53Z'
    checked: {ac: [2]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The prover does not follow a rule through elm/json's decoders, through a function that only passes items on, or through one that is given on as a value. So right programs are refused.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Rules on a type are proved through its derived JSON decoder
- [x] #2 Functions passed as arguments to a proved function no longer leave a gap
- [ ] #3 The prover scores in mise run check stay green
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Half done in the branch feature/prover-gaps, not on GitHub. The prover's own tests and every wrong program there behave as they should; 9 right programs are not proved yet. Next: an arbitrary value of a type that contains itself is one of which nothing is known (namedValue in Proof/Values.elm), and then List.map-like calls with a rule on the items.

Published: calls of elm/json give any value of their type, and a function given to Encode.list or through >> is asked for the items only. Two JSON values were taken to be equal, which is fixed. Still open: a derived Decoder of a type with a rule, which is TASK-2, and functions that call themselves, which is TASK-116.

Rules are kept inside other types now (TASK-2). Still open for the first criterion: the result of Json.read with a derived reader counts as tested, not as proved.
<!-- SECTION:NOTES:END -->
