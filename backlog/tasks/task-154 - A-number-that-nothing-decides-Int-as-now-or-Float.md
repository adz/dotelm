---
id: TASK-154
title: 'A number that nothing decides: Int, as now, or Float'
status: To Do
assignee: []
created_date: '2027-01-02T11:26:05Z'
updated_date: '2027-01-02T11:26:13Z'
field_updated_at:
  content: '2027-01-02T11:26:13.156Z'
labels:
  - language
  - elm
  - owner-decides
milestone: m-1
dependencies: []
references:
  - TASK-125
priority: medium
type: bug
ordinal: 150000
workflow_history:
  - at: '2027-01-02T11:26:05Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
`Debug.log "half" (2 ^ -1)` stops with F003 in dotelm, and prints 0.5 in Elm 0.19.1. Nothing in it says whether the number is an `Int` or a `Float`. Elm on JavaScript has one kind of number, so it never has to choose. dotelm takes `Int`, which only [core.md](../../dev-docs/core.md) says.

The advice in the error is `toFloat n ^ -1`, which does not say that the numbers were taken as `Int`.

Two programs of the Elm test suite show it: `elm/StandardA87NumberDefaultCopyTest` and `elm/StandardA93MutualNumberDefaultTest`. The definition of Elm that comes with the suite takes `Float`.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed which one it is
- [ ] #2 docs/language.md says it, with an example
- [ ] #3 With Int, the error for a negative power says that the number was taken as an Int and how to make it a Float
- [ ] #4 tools/ElmSuite/differences.txt agrees with the decision
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2027-01-02T11:26:13Z by Duo

> Does a number that nothing decides stay an `Int`, or become a `Float` as in Elm?
>
> - **Stay an `Int`:** it keeps all its digits and an overflow is told. `2 ^ -1` still stops, now with an error that says why, and docs/language.md names the difference.
> - **Become a `Float`:** `2 ^ -1` is 0.5 as in Elm. Beyond 2^53 such a number loses digits without a word, and code without signatures can change what it does.
>
> Recommended: stay an `Int`, with the better error and the line in the documentation.
<!-- SECTION:QUESTIONS:END -->
