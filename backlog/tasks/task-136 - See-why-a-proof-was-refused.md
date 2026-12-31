---
id: TASK-136
title: See why a proof was refused
status: To Do
assignee:
  - Duo
created_date: '2026-12-31T08:00:42Z'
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
- [ ] #1 dotelm prove --why NAME shows for each open step of that rule or definition where it is, what was known, what was asked and what z3 answered
- [ ] #2 A step that z3 was never asked about says so, with the reason
- [ ] #3 The text for z3 is shown on request, and z3 gives the same answer to it
- [ ] #4 A short list says for every definition whether its rules are proved, tested only or refused
- [ ] #5 inspect and the MCP server give the same answer
- [ ] #6 Tried on refusals that were met, among them the result of a reader (TASK-1), and docs/checks.md shows one
<!-- AC:END -->
