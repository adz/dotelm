---
id: TASK-1
title: Close the prover gaps with derived elm/json code
status: To Do
assignee: []
created_date: '2026-12-29T12:04:22Z'
updated_date: '2026-12-29T13:23:47Z'
field_updated_at:
  content: '2026-12-29T13:23:47.582Z'
  status: '2026-12-29T13:23:47.582Z'
labels:
  - prover
  - json
milestone: m-0
dependencies: []
priority: high
ordinal: 1000
workflow_history:
  - at: '2026-12-29T12:04:22Z'
    status: In Progress
  - at: '2026-12-29T13:23:47Z'
    from: In Progress
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The prover does not follow a rule through elm/json's decoders, through a function that only passes items on, or through one that is given on as a value. So right programs are refused.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Rules on a type are proved through its derived JSON decoder
- [ ] #2 Functions passed as arguments to a proved function no longer leave a gap
- [ ] #3 The prover scores in mise run check stay green
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Half done in the branch feature/prover-gaps, not on GitHub. The prover's own tests and every wrong program there behave as they should; 9 right programs are not proved yet. Next: an arbitrary value of a type that contains itself is one of which nothing is known (namedValue in Proof/Values.elm), and then List.map-like calls with a rule on the items.
<!-- SECTION:NOTES:END -->
