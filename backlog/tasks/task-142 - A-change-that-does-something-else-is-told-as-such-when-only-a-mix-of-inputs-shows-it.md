---
id: TASK-142
title: >-
  A change that does something else is told as such when only a mix of inputs
  shows it
status: Done
assignee:
  - Duo
created_date: '2026-12-31T13:50:54Z'
updated_date: '2027-01-02T10:18:38Z'
field_updated_at:
  status: '2027-01-02T10:18:38.157Z'
  assignee: '2027-01-02T10:04:36.570Z'
  content: '2027-01-02T10:18:38.157Z'
labels:
  - prover
dependencies: []
priority: high
type: bug
ordinal: 138000
workflow_history:
  - at: '2026-12-31T13:50:54Z'
    status: To Do
  - at: '2027-01-02T10:04:36Z'
    from: To Do
    status: In Progress
  - at: '2027-01-02T10:18:38Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
`dotelm mutate` calls a change "may be equivalent" when none of its inputs showed a difference, and `dotelm check` then says nothing at all. For a function with a number and a `Bool` or two this happens to changes that plainly matter.

Found in a tank controller with the release 0.2.0: the drain was changed to stop at once. All 46 rules and 5 tests still passed, and `check` said OK. Of 200 changes to that program none was told as too weak and 88 as maybe equivalent, among them three that break the drain.

The smallest program that shows it:

```elm
module Tank exposing (Phase(..), scan)


type Phase
    = Idle
    | Draining


type alias Inputs =
    { level : Int, tooFull : Bool }


scan : Inputs -> Phase -> ( Phase, Bool )
scan inputs phase =
    returns ( next, isOpen )
    ensures not isOpen || next == Draining
    if inputs.level < 0 || inputs.level > 100 || inputs.tooFull then
        ( Idle, False )

    else
        case phase of
            Idle ->
                ( Idle, False )

            Draining ->
                if inputs.level <= 5 then
                    ( Idle, False )

                else
                    ( Draining, True )
```

`if inputs.level <= 5 ...` -> `( Idle, False )` is told as "may be equivalent". `scan { level = 50, tooFull = False } Draining` shows the difference. Without `tooFull` the same change is told as too weak.

The inputs come from `mutationCases` in Proof/Differing.elm. The numbers of the program are tried with all `Bool`s and constructors at 0 or all at 1, or one at a time beside zeros. Only numbers from -2 to 2 are tried in every combination, and random numbers seldom fall between 0 and 100. So a level inside its range, `tooFull` off and `Draining` never meet.

A way that may be better than more samples: ask z3 for arguments for which the two versions differ, as it is asked about a rule, and run what it finds.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The program above has its change told as too weak, with arguments that show it
- [x] #2 A test has a function with two ranges of numbers, two Bools and a custom type, and changes that matter there are told as too weak
- [x] #3 dotelm check tells of them too
- [x] #4 A change that really does the same is still not told as too weak
<!-- AC:END -->
