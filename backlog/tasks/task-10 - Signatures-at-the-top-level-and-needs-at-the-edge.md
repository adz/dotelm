---
id: TASK-10
title: Signatures at the top level and needs at the edge
status: Done
assignee: []
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-29T13:22:06Z'
field_updated_at:
  status: '2026-12-29T13:22:06.537Z'
  labels: '2026-12-29T12:51:19.060Z'
  content: '2026-12-29T13:22:06.537Z'
labels:
  - language
milestone: m-1
dependencies: []
priority: high
ordinal: 10000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
  - at: '2026-12-29T12:41:37Z'
    checked: {ac: [1]}
  - at: '2026-12-29T12:41:38Z'
    from: To Do
    status: In Progress
  - at: '2026-12-29T12:46:08Z'
    from: In Progress
    status: To Do
  - at: '2026-12-29T12:51:19Z'
    from: To Do
    status: In Progress
  - at: '2026-12-29T13:22:06Z'
    checked: {ac: [1]}
  - at: '2026-12-29T13:22:06Z'
    checked: {ac: [2]}
  - at: '2026-12-29T13:22:06Z'
    checked: {ac: [3]}
  - at: '2026-12-29T13:22:06Z'
    checked: {ac: [4]}
  - at: '2026-12-29T13:22:06Z'
    from: In Progress
    status: Done
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A top-level definition without a signature is told, and so is an exposed one, or main, with effects that it doesn't list. The message has the line to add. It is an error by default, and a project can make it a warning in dotelm.json, as with repeated imports. What a program means does not depend on these lines, and the code of others is not asked for them.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Each missing line is told with the exact text to add
- [x] #2 dotelm check --fix writes all of them, and the check then passes
- [x] #3 Packages, examples, templates and documents have them
- [x] #4 A check after an edit is not slower
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
dotelm check asks for a signature on every top-level definition (L001), and for needs on what a module exposes and on main (L002). check --fix and test --fix write them. A project can have warnings with missingLines in dotelm.json.
<!-- SECTION:FINAL_SUMMARY:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:32Z

> Must an exposed function, and main, always list its effects with needs? The compiler works them out for private ones. Recommended: yes, so that a reader sees at the edge of a module what it can touch.

Answered 2026-12-29T12:36:28Z

> Yes

### Q2

Asked 2026-12-29T12:46:08Z

> New proposal, in place of the first answer: may the effects be worked out like types, so that needs is optional and checked where it is written? dotelm new then writes it on main, and the editor and dotelm docs show what was worked out. Recommended: yes.

Answered 2026-12-29T12:51:18Z

> Decided otherwise, on 29 Dec: a signature on every top-level definition, needs on what a module exposes and on main. Strict by default, a warning by a setting in dotelm.json, and dotelm check --fix writes the lines. Private functions are worked out. The code of others is not asked.
<!-- SECTION:QUESTIONS:END -->
