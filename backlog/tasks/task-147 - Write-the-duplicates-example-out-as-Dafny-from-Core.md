---
id: TASK-147
title: Write the duplicates example out as Dafny from Core
status: Done
assignee:
  - Duo
created_date: '2027-01-01T14:03:34Z'
updated_date: '2027-01-02T11:16:21Z'
field_updated_at:
  status: '2027-01-02T11:16:21.355Z'
  assignee: '2027-01-02T10:36:25.204Z'
  content: '2027-01-02T11:16:21.355Z'
labels:
  - prover
milestone: m-3
dependencies: []
references:
  - examples/duplicates
documentation:
  - dev-docs/prover.md
priority: high
type: spike
ordinal: 143000
workflow_history:
  - at: '2027-01-01T14:03:34Z'
    status: To Do
  - at: '2027-01-02T10:36:25Z'
    from: To Do
    status: In Progress
  - at: '2027-01-02T11:16:21Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4, 5]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
dotelm works out its proofs with its own code, about 19,700 lines, and every new kind of rule needs more of it. Dafny does this work already, on z3 as dotelm does, and it also proves code that changes data in place. It is a .NET package under the MIT licence. So the aim is that dotelm writes its Core out as Dafny and calls it, and does not copy its code: the part that would have to be copied is larger than the prover.

A trial with Dafny 4.11.0 and z3 5.5.0 used a translation of the example by hand. Dafny proved all of it in 2.4 s and refused the false rules. It needed three additions: which argument gets smaller, for two functions that call themselves with it in second place, and how far to unfold the list of table sizes. dotelm already works out the first.

Dafny divides differently from Elm where a number is negative, so `//` has to be written out. `Float`, functions kept inside data and the length of a text were not tried.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Dafny proves every rule of `examples/duplicates` from a file that is written out from Core, with nothing added by hand
- [x] #2 It refuses the function of TASK-143 that promises False, and a wrong bound of 65,700 in the example with the input that shows it
- [x] #3 Arithmetic is that of Elm in 64 bits, with tests for `//`, `modBy` and `remainderBy` on negative numbers and for overflow
- [x] #4 A definition that cannot be written out is named with the reason, and no rule that rests on it is told as proved
- [x] #5 The same source gives the same Dafny file, byte for byte
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
`Proof/Dafny.elm` writes a project's rules out from Core, and Dafny 4.11.0 proves all 81 of `examples/duplicates` from that file, as the prover here does. Nothing is added by hand: which argument gets smaller comes from `Proof.Induction`, and how far to unfold the list of table sizes comes from its length. `DafnyTests` runs it, no command does yet.

Both take the same time on one machine, the whole command from a cold start: Dafny 3.8 to 4.1 s, `dotelm prove` 3.8 to 3.9 s. The 2.4 s of the trial was for the translation by hand.

- The functions that promise False are refused, and so is the bound of 65,700, with a number between 65,536 and 65,700 as the input.
- The fixtures with rules that are there to trick a prover give no proof of a rule that fails in the compiled program.
- While these tests were written, elm/core's `String` came out as a type with one value, so two texts were always equal and a false rule was proved. Types that only the compiler or .NET knows are now left out, and a test holds that.

Left out, each with its reason: records (17 definitions in the projects of this repository), types with rules (13), and also texts, characters, `Float`, `Dict`, `Set`, `Array`, and rules for every kind of number. So records come first in TASK-148. Dafny doesn't say that a rule holds only because nothing meets what it requires.
<!-- SECTION:FINAL_SUMMARY:END -->
