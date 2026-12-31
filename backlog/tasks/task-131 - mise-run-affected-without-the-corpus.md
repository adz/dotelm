---
id: TASK-131
title: mise run affected without the corpus
status: Done
assignee:
  - Duo
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T08:42:22Z'
field_updated_at:
  status: '2026-12-31T08:42:22.672Z'
  assignee: '2026-12-31T07:59:48.207Z'
  content: '2026-12-31T08:42:22.672Z'
labels: []
milestone: m-9
dependencies: []
priority: medium
ordinal: 130000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
  - at: '2026-12-31T08:08:38Z'
    from: To Do
    status: In Progress
  - at: '2026-12-31T08:42:22Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
One formatter test needs the folder that DOTELM_CORPUS names. Where that setting is missing, mise run affected can never pass, so it runs the same tests again each time. Leave out that one test there and say so.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 Without DOTELM_CORPUS, mise run affected leaves out only the test that needs it, and says so
- [x] #2 With DOTELM_CORPUS nothing changes
- [x] #3 mise run check still fails without DOTELM_CORPUS
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
A test says in its text which setting it needs. Where DOTELM_CORPUS is missing, affected leaves out the one test that needs it, names it, and does not remember it as passed. With the setting the same tests are picked as before. mise run check does not use affected and still fails without it. Tried for real as an ordinary user: 1508 of 1508 passed, and the second run had nothing to do.
<!-- SECTION:FINAL_SUMMARY:END -->
