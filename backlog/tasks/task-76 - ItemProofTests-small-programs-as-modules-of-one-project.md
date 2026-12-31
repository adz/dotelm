---
id: TASK-76
title: ItemProofTests small programs as modules of one project
status: Done
assignee:
  - Duo
created_date: '2026-12-29T12:04:31Z'
updated_date: '2026-12-31T12:47:48Z'
field_updated_at:
  status: '2026-12-31T12:47:48.452Z'
  assignee: '2026-12-31T07:59:47.673Z'
  content: '2026-12-31T12:47:48.452Z'
labels:
  - tests
milestone: m-9
dependencies: []
priority: medium
ordinal: 76000
workflow_history:
  - at: '2026-12-29T12:04:31Z'
    status: To Do
  - at: '2026-12-31T12:45:59Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T12:47:48Z'
    from: In Progress
    status: Done
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
ItemProofTests small programs as modules of one project.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The small programs of ItemProofTests are modules of one project
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
The small programs of ItemProofTests, and of KeptRuleTests, RecordRuleTests and TreeProofTests too, are modules of projects of 20 each. One project for all is slower, because the prover goes through the definitions of the whole project for every goal: 44 modules take 6.5 s and 87 take 19 s. ItemProofTests went from 44 to 17 s on the same machine with 4 cores, with the same cases.
<!-- SECTION:FINAL_SUMMARY:END -->
