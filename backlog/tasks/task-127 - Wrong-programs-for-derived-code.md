---
id: TASK-127
title: Wrong programs for derived code
status: In Progress
assignee: []
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T05:04:18Z'
field_updated_at:
  status: '2026-12-31T05:04:18.016Z'
labels:
  - json
  - prover
milestone: m-0
dependencies: []
references:
  - TASK-3
priority: high
type: task
ordinal: 126000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
  - at: '2026-12-31T05:04:18Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A wrong program that dotelm check proves is worse than a right one that it refuses. TASK-3 found two that were proved: a decoder made from a function handed on as a value, and one made step by step with Decode.succeed. Try the other ways to break the rule of a type in code that deriving writes, or that is written by hand beside it. What is accepted wrongly is repaired here.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Each way that elm/json and Json.and give to make a decoder has a wrong program that is refused
- [ ] #2 Wrong writers, and wrong libraries for a deriving line, are refused too
- [ ] #3 Every wrong program that was proved is refused now, and its right twin still passes
- [ ] #4 Each of these programs is a test
<!-- AC:END -->
