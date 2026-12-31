---
id: TASK-136
title: See why a proof was refused
status: Done
assignee:
  - Duo
created_date: '2026-12-31T08:00:42Z'
updated_date: '2026-12-31T08:54:07Z'
field_updated_at:
  status: '2026-12-31T08:54:07.304Z'
  content: '2026-12-31T08:54:07.304Z'
labels:
  - prover
  - tools
milestone: m-3
dependencies: []
references:
  - TASK-1
  - TASK-130
priority: high
type: enhancement
ordinal: 129700
workflow_history:
  - at: '2026-12-31T08:00:42Z'
    status: To Do
  - at: '2026-12-31T08:21:09Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T08:54:07Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4, 5, 6]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A refused rule says what is not proved and not why. Finding out took a wrapper around z3 that kept every question, a patch of the prover that wrote the name of each goal into it, and a script that listed which definitions were refused.

For one rule or definition the tool should show, in words that need no knowledge of the prover:

- which step stayed open: the rule, the place in the source and the case it is in
- what was known there, as conditions on the names of the source
- what was asked, and what z3 answered: false for these values, no answer in the time given, or never asked and for what reason

This goes on `dotelm prove`, as `--why NAME`, and not into a new command. The text for z3 is shown only on request. `inspect` and the MCP server get the same answer. The language stays as it is.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 dotelm prove --why NAME shows for each open step of that rule or definition where it is, what was known, what was asked and what z3 answered
- [x] #2 A step that z3 was never asked about says so, with the reason
- [x] #3 The text for z3 is shown on request, and z3 gives the same answer to it
- [x] #4 A short list says for every definition whether its rules are proved, tested only or refused
- [x] #5 inspect and the MCP server give the same answer
- [x] #6 Tried on refusals that were met, among them the result of a reader (TASK-1), and docs/checks.md shows one
<!-- AC:END -->

## Implementation Plan

<!-- SECTION:PLAN:BEGIN -->
1. The prover keeps, for the wanted rule or definition only, each step that it could not finish: the place, the check it made there, what it tried, and every question to z3 with its answer. Without --why nothing is kept and no question changes.
2. A step is written with the names of the source: what the branches, names and rules around the place say comes under 'Known', the condition under 'Asked', and each way that was tried under 'Tried' with its result.
3. dotelm prove --why NAME prints that, --z3 adds the questions, --format json has the same in fields. NAME is a definition, or a rule as the messages write it.
4. dotelm prove --list prints one line for each definition with a rule: proved, tested only, refused or false.
5. inspect and the MCP server take why for prove.
<!-- SECTION:PLAN:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
dotelm prove --why NAME tells for a definition, or for one of its rules, each condition that stayed open: the place, what is known there and what was asked, in the words of the source, and each way that was tried with what came of it. A step that z3 was not asked about says why. --z3 adds each question with its answer, --format json gives fields, and --list has a line for each definition with a rule. inspect and the MCP server take why for prove.

Not told: the single steps of an induction. Tried on the shared codec, the readers of TASK-1 and derived code. It showed at once that derived readers with a rule on text, Float or List.sort are refused although they test that very rule, which goes into TASK-1.
<!-- SECTION:FINAL_SUMMARY:END -->
