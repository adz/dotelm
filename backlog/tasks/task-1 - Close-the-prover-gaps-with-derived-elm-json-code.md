---
id: TASK-1
title: Close the prover gaps with derived elm/json code
status: In Progress
assignee:
  - Duo
created_date: '2026-12-29T12:04:22Z'
updated_date: '2026-12-31T09:58:58Z'
field_updated_at:
  status: '2026-12-31T08:48:19.906Z'
  assignee: '2026-12-31T07:59:45.948Z'
  content: '2026-12-31T09:58:58.809Z'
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
  - at: '2026-12-31T08:48:19Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T09:58:58Z'
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The prover does not follow a rule through elm/json's decoders, through a function that only passes items on, or through one that is given on as a value. So right programs are refused.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Rules on a type are proved through its derived JSON decoder
- [x] #2 Functions passed as arguments to a proved function no longer leave a gap
- [ ] #3 The prover scores in mise run check stay green
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Half done in the branch feature/prover-gaps, not on GitHub. The prover's own tests and every wrong program there behave as they should; 9 right programs are not proved yet. Next: an arbitrary value of a type that contains itself is one of which nothing is known (namedValue in Proof/Values.elm), and then List.map-like calls with a rule on the items.

Published: calls of elm/json give any value of their type, and a function given to Encode.list or through >> is asked for the items only. Two JSON values were taken to be equal, which is fixed. Still open: a derived Decoder of a type with a rule, which is TASK-2, and functions that call themselves, which is TASK-116.

Rules are kept inside other types now (TASK-2). Still open for the first criterion: the result of Json.read with a derived reader counts as tested, not as proved.

The derived reader and writer themselves are proved now, also with a Dict and with types that contain themselves (TASK-127 to TASK-129). What is left of the first criterion is what comes out of a reader. In `readLine : Decode.Value -> Maybe Line` with `readLine value = Decode.decodeValue lineFromJson value |> Result.toMaybe`, the rule is NOT CHECKED. Json.read of a String is tested and not proved. The cause: a rule of a result also says that the function never faults, and the prover does not show that for a reader that holds functions. The rule itself follows from the types, for whenever a value comes out.

What comes out of a reader is proved now: a result such as Maybe Line from Json.read or Decode.decodeValue, and calls that are given such a value, also through List.map, folds, a Dict and functions joined with >>. A rule that no solver knows, such as one on String.trim or Dict.member, is proved where the code makes that very test, as a derived reader does. 46 right programs and 79 wrong ones are in tests/DotElm.Tests/fixtures/kept/Received.elm and Tested.elm.

Not proved, only tested: a value that comes back out of a type of one's own (limitFromTwo) and the result of a function that calls itself when it is needed for the rule (limitRecursive).

Only the prover scores are left (criterion 3). They come from scripts/scores.sh, which needs the corpus.
<!-- SECTION:NOTES:END -->
