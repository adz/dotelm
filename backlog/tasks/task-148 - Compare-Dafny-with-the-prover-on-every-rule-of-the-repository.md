---
id: TASK-148
title: Compare Dafny with the prover on every rule of the repository
status: Done
assignee:
  - Duo
created_date: '2027-01-01T14:03:34Z'
updated_date: '2027-01-02T13:55:29Z'
field_updated_at:
  status: '2027-01-02T13:55:29.389Z'
  assignee: '2027-01-02T11:20:36.050Z'
  content: '2027-01-02T13:55:29.389Z'
labels:
  - prover
milestone: m-3
dependencies:
  - TASK-147
references:
  - tests/expected-scores.txt
documentation:
  - dev-docs/prover.md
priority: high
type: spike
ordinal: 144000
workflow_history:
  - at: '2027-01-01T14:03:34Z'
    status: To Do
  - at: '2027-01-02T11:20:36Z'
    from: To Do
    status: In Progress
  - at: '2027-01-02T13:55:29Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4, 5, 6]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
One example says little about the rest. Before `dotelm check` depends on Dafny, it has to be known which rules it proves, which it does not, and how long it takes on more than one small program.

In the trial by hand, sums, folds and functions joined with `>>` were proved with no help (TASK-24 and TASK-28), and a rule about a search tree needed two lemmas (TASK-26). The sums were proved for whole numbers without a limit, and in 64 bits a sum can overflow.

If fewer than three rules in four pass, find out which parts of the language are missing before going on.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Every rule of the examples, packages, templates and fixtures is tried, and those that cannot be written out are counted by reason
- [x] #2 No rule that is known to be false is proved
- [x] #3 The rules that only the present prover proves and those that only Dafny proves are listed, with what each kind would need
- [x] #4 Times and memory are measured with a Dafny that stays running: everything again, and one changed function
- [x] #5 It says whether TASK-24, TASK-26 and TASK-28 are answered by Dafny
- [x] #6 The result is a recommendation that the owner can decide on: go on, or stop and why
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
**Recommendation: go on, with Dafny asked first and the prover here for what it leaves open.** Dafny proves 590 of the 703 rules that the prover here proves, which is more than three in four, and no false one. In examples, packages and templates it is 131 of 138. Dafny's own types do most of what 6,700 lines of the prover do (`Contracts`, `Kept`, `Handed`, `RulePlaces`, `Tested`, `CallbackInputs`), from 4,500 lines that write a project out. The gain is code that goes away, a proof by a prover that others use too, and lemmas by hand where a proof needs one. It is not more rules: of what the prover here leaves open, Dafny proves 7. What it costs is in the last part.

## All rules (1,211 in 88 projects, `tools/TwoProvers`)

| Prover here | Dafny proves | Dafny refuses | Left out |
|---|---|---|---|
| proved (703) | 590 | 103 | 10 |
| open (131) | 7 | 99 | 25 |
| refused (212) | 4 | 194 | 14 |
| refuted (165) | 0 | 147 | 18 |

Not in there: `examples/shop/shop` and `packages/flat-array`, which can't be checked alone, and the private corpus.

The 67 that can't be written out, by reason: functions for every record with some fields (30), rules about what a program is given at its start (19), functions that are given a decoder or a task, which can hold one that faults (5), types that Dafny doesn't find out (4), `==` of functions or for any type (6), and functions of .NET (3).

## No false rule

The 4 rules that the prover here refuses and Dafny proves are in `Shares`. They are about a codec that is handed on, and Dafny refuses the place that then uses it wrongly. All 312 functions named `wrong` in the fixtures `kept` were gone through: the only ones that nothing is said against break no rule themselves. While this was written, 9 rules about what a program is given at its start came out as proved and were false. A test holds that now, and so for `==` of a `Float` and of any type, which was wrong on main.

## Only the prover here (103)

- 58 are beside a wrong rule in the same function or call one. Dafny's answer is for a whole function.
- 14 write a tree as Json with `List.map` (`Deep`). Dafny has to see that an item is smaller than its tree.
- 15 add in a fold, where the sum could be too large (`Received`, `Handed`, `Programs`). The rule asked about is right, but not that the function never faults.
- 6 are about the search tree and need its two lemmas called in `insert`.
- 5 multiply or divide numbers that aren't known, and run out of steps (`Control.Logic.smooth`, `readingNeverLowersLitres`, a square).
- 2 check a value after it is made (`Account.fromInt`). The type has to be asked for after the check.
- 3 are single ones: `everyQuestionEndsOnce`, `rightLoop` and `passOn`.
- 10 are left out: 6 are for every record with some fields.

## Only Dafny (7, apart from the 4 in `Shares`)

`limitFromTwo`, `limitRecursive` (2) and `wrongFromOne`, which follow a value of a decoder through a type and a function that calls itself. `insert` of `trees/arithmetic`, and `halves` twice, which holds because nothing meets what it requires. The prover here tells that, and Dafny doesn't.

## Time and memory, both staying running, 4 cores

| | `examples/duplicates`, here | Dafny | `packages/control`, here | Dafny |
|---|---|---|---|---|
| Everything again | 2.8 s | 1.5 s | 7.2 s | 0.9 s |
| One changed function, with what uses it | 1.7 s | 1.1 s | 3.1 s | 0.7 s |
| Memory at most | 1.7 GB | 1.7 GB | 1.6 GB | 1.6 GB |

The prover here also runs each open rule with examples, and that is in its time. Writing the program out takes another 0.1 s. A wrong rule about a list can use all its steps, about 15 s for the worst one. This computer is slower than the one of TASK-149, where everything again took 0.6 s.

For the questions of `duplicates`, z3 alone needs 1.1 s on one core, with Dafny's basic rules read each time. So with all 4 cores in use, a fast port of what Dafny does around z3 could get everything again from 1.5 s to about 0.3 s at best.

## TASK-24, TASK-26 and TASK-28

- TASK-24: in part. Dafny goes through a list by itself for a rule in `checks`, also with a fold. A rule that has to be made more general first, such as `List.foldl max 0 values >= 0`, needs a lemma by hand, and the prover here leaves that one open too.
- TASK-26: yes, with two lemmas. With `insertBelow` and `insertAbove` called in `insert`, Dafny proves the search tree. That was done in the Dafny file by hand.
- TASK-28: yes. `(first >> second) value` is written as `second (first value)`, and functions joined for a whole list are proved as well.

## What going on costs (TASK-149)

- Dafny adds about 46 MB to a release.
- What it refuses has to be told in terms of the Elm source. The examples that fail stay with the prover here.
- The 45 rules that only the prover here proves stay with it, or get a lemma. Its parts go one at a time, when nothing is lost by that.
- What is written out is trusted: a mistake there is a false proof. `DafnyTests` has the wrong rules that hold it.
<!-- SECTION:FINAL_SUMMARY:END -->
