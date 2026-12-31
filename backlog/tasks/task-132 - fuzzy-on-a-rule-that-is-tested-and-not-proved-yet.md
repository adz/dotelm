---
id: TASK-132
title: fuzzy on a rule that is tested and not proved yet
status: To Do
assignee:
  - Duo
created_date: '2026-12-31T05:28:01Z'
updated_date: '2026-12-31T07:59:46Z'
field_updated_at:
  labels: '2026-12-31T05:31:17.084Z'
  content: '2026-12-31T07:26:30.507Z'
  assignee: '2026-12-31T07:59:46.297Z'
labels:
  - prover
  - language
milestone: m-3
dependencies: []
priority: medium
ordinal: 131000
workflow_history:
  - at: '2026-12-31T05:28:01Z'
    status: To Do
  - at: '2026-12-31T05:31:17Z'
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A rule that is not proved yet can be released with an entry in release-exceptions.json, and nothing in the source shows it. The word `fuzzy` would, and could ask for more samples. A sketch, not a decided syntax:

```elm
insert value tree =
    ensures count result <= count tree + 1
    fuzzy { count = 5000, size = 30 } ensures isSorted result
    ...
```

- It is a word on one `ensures`, or on one rule in checks/. The count and the size can be left out.
- Each condition is judged alone. The others beside it still have to be proved, and each `fuzzy` one has an entry of its own, such as `Bst.insert/ensures2`.
- The proof always comes first. `fuzzy` only changes the samples that run when none is found: today 64 cases, up to 4,096 for lists and trees with at most 3 items or constructors, in 2 seconds.
- It never lifts the release gate. The rule still needs its entry with a reason, as now. A rule that fails or is refused can have neither.
- When a full check proves the rule, `fuzzy` on that one is an error that says to remove it. An entry for a proved rule stops a release already.
- A rule means the same in every folder. Bool functions exposed in tests/ stay rules, for which samples are not enough.
- What can never be proved, such as effects outside, is a `fuzz` or `Simulate` test in tests/.
- Values come from the types of the arguments, as now. Cases that break a `requires` or an `invariant` do not count, and the answer says how many did.

Risks:

- Whoever writes the code, a person or a language model, can add to release-exceptions.json too. The documents say that a person reviews it, but nothing checks that. A check could name each entry that is new since the last commit.
- What a proof may take is counted in steps of z3 since dfcad71, and is the same on every computer. Only a z3 that hangs, after 10 seconds, could make `fuzzy` an error on one computer and needed on another.
- An entry can also be for a `requires` at a call, or for the rule of a type in a signature. Neither has an `ensures` for the word to stand before.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has answered the questions
- [ ] #2 fuzzy with a count and a size sets the samples of that rule, and the proof is still tried first
- [ ] #3 fuzzy on a rule that a full check proves is an error that says to remove it
- [ ] #4 A release still needs the entry with its reason
- [ ] #5 docs/checks.md and docs/language.md describe it
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-31T05:28:01Z

> Is `fuzzy` wanted, when release-exceptions.json covers the release already? Recommended: yes, as it shows in the source that a rule is not proved, and it goes away when it is.

Answered 2026-12-31T05:31:16Z

> Yes.

### Q2

Asked 2026-12-31T05:28:01Z

> Does an entry in release-exceptions.json count only when its rule says `fuzzy`? Recommended: yes, for an `ensures` and a rule in checks/. A `requires` at a call and the rule of a type have no place for the word, so there the entry is enough. A project that has entries now gets an error at its next release that names each rule and where to write `fuzzy`.

Answered 2026-12-31T05:31:16Z

> Yes, for an `ensures` and a rule in checks/. Elsewhere the entry is enough. Projects with entries get an error that names each rule and where to write the word.

### Q3

Asked 2026-12-31T05:28:02Z

> Is it an error when too few cases count, because most break a `requires` or an `invariant`? Recommended: yes, below 64, which is what a simple rule runs today, unless every value there is was tried.

Answered 2026-12-31T05:31:16Z

> Yes, below 64, unless every value there is was tried.

### Q4

Asked 2026-12-31T05:28:02Z

> Should `fuzzy` do without generators of your own? Recommended: yes. Where the values from the types are not good enough, write a `fuzz` test, which has them.

Answered 2026-12-31T05:31:16Z

> Yes, without them. A `fuzz` test has them.

### Q5

Asked 2026-12-31T05:28:42Z

> When several conditions of a function are not proved, is `fuzzy` written on each of them, or once around a block? Recommended: on each. Then taking it away from one that is proved changes one line, and a condition that is added later is not covered unseen.

Answered 2026-12-31T05:31:16Z

> On each condition.

### Q6

Asked 2026-12-31T05:28:42Z

> May `fuzzy` stand on an `invariant`? Each function that gives the type has to keep it, so the word there would count for all of them. Recommended: no. The entry alone names the one function that is not proved, such as `Bst.insert/Tree.invariant1`.

Answered 2026-12-31T05:31:16Z

> No. The entry alone names the function.
<!-- SECTION:QUESTIONS:END -->
