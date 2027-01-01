---
id: TASK-145
title: >-
  prove --why tells what was tried for a rule that is proved only for short
  lists
status: To Do
assignee: []
created_date: '2027-01-01T13:11:56Z'
labels:
  - prover
dependencies: []
priority: medium
type: bug
ordinal: 141000
workflow_history:
  - at: '2027-01-01T13:11:56Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
For a rule that is "proved up to 3 list elements", `dotelm prove --why` says "No condition could be made of it, so nothing was asked of z3. The message above says why." But the message above says that it was proved for short lists, so conditions were made and asked. This is the case where one most wants to know what is missing for a proof about all lists.

```elm
module Hidden exposing (keeps)


append : List Int -> List Int -> List Int
append left right =
    case left of
        [] ->
            right

        first :: later ->
            append later (first :: right)


keeps : List Int -> Bool
keeps values =
    append values [] == append (append (append values []) []) []
```

`dotelm prove --project . --why Hidden.keeps` shows it.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 For the program above --why shows what was tried for lists of any length and where that stopped
- [ ] #2 It also says that the rule was then asked for short lists, and up to which length
- [ ] #3 The sentence that no condition could be made is only said when none was
- [ ] #4 The same is in --format json
<!-- AC:END -->
