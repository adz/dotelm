---
id: TASK-150
title: Prove libraries that change data in place
status: To Do
assignee: []
created_date: '2027-01-01T14:03:35Z'
labels:
  - prover
milestone: m-3
dependencies:
  - TASK-13
  - TASK-149
references:
  - packages/flat-array
priority: medium
type: feature
ordinal: 146000
workflow_history:
  - at: '2027-01-01T14:03:35Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Libraries should be able to change data in place where speed needs it, and be proved all the same. As much as possible is not an effect: what is made inside a function and gone when it returns stays pure for callers. Only what lives on between calls is an effect, with a contract that says what it changes.

Core logic stays fast, as it sees the contract and never the code. A slow proof of a library is remembered.

In a trial by hand, Dafny proved both cases, and a connection that refuses a send after close, in about 2 s together.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A function that changes an array it made itself is proved, and callers see a pure function with no effect in `needs`
- [ ] #2 A growing buffer with push, get and set is proved, and its contract says what changes and what stays
- [ ] #3 Refused: reading past the end of the buffer, changing it without saying so, and using a value after it was given up
- [ ] #4 A program that uses such a library is checked from its contract alone, without its code
- [ ] #5 The answers for the library are kept, and a program that uses it does not prove them again
<!-- AC:END -->
