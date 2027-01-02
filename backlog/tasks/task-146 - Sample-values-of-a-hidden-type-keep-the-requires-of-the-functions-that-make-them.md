---
id: TASK-146
title: >-
  Sample values of a hidden type keep the requires of the functions that make
  them
status: Done
assignee:
  - Duo
created_date: '2027-01-01T13:11:56Z'
updated_date: '2027-01-02T10:33:56Z'
field_updated_at:
  status: '2027-01-02T10:33:56.103Z'
  assignee: '2027-01-02T10:16:36.405Z'
  content: '2027-01-02T10:33:56.103Z'
labels:
  - prover
dependencies: []
priority: high
type: bug
ordinal: 142000
workflow_history:
  - at: '2027-01-01T13:11:56Z'
    status: To Do
  - at: '2027-01-02T10:16:36Z'
    from: To Do
    status: In Progress
  - at: '2027-01-02T10:33:56Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Code that is right gets Q002, so `dotelm check` refuses it. To try a rule about a type whose constructors are not exposed, the prover makes values with the exposed functions of its module. It calls them with arguments that break their `requires`. The fault of that call is then told as a fault of the rule.

```elm
module Marks exposing (Marks, first, none, over)


type Marks
    = None
    | Mark Int Marks


none : Marks
none =
    None


over : Int -> Marks -> Marks
over number marks =
    requires number < 9223372036854775807
    Mark (number + 1) marks


first : Marks -> Int
first marks =
    ensures result > -9223372036854775808
    case marks of
        None ->
            0

        Mark number _ ->
            number
```

`Q002: expected first/ensures1 returns True without a fault for all its arguments; found fails: F001: 9223372036854775807 + 1 at src/Marks.elm Marks.over:17:10; arguments (Marks.over 9223372036854775807 Marks.none)`

No program can make that value, since the call is refused. The promise is true for every value that a program can make: `over` never adds 1 to the largest number, so no mark is the smallest.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 No counterexample holds a call that breaks a requires
- [x] #2 The program above is not refuted, in prove and in check
- [x] #3 A false promise about such a type is still refuted, with a value that can be made
- [x] #4 When too few values keep the requires, the answer says how many were tried
<!-- AC:END -->
