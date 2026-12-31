---
id: TASK-131
title: mise run affected without the corpus
status: To Do
assignee:
  - Duo
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T07:59:48Z'
field_updated_at:
  assignee: '2026-12-31T07:59:48.207Z'
labels: []
milestone: m-9
dependencies: []
priority: medium
ordinal: 130000
workflow_history:
  - at: '2026-12-31T05:04:06Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
One formatter test needs the folder that DOTELM_CORPUS names. Where that setting is missing, mise run affected can never pass, so it runs the same tests again each time. Leave out that one test there and say so.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Without DOTELM_CORPUS, mise run affected leaves out only the test that needs it, and says so
- [ ] #2 With DOTELM_CORPUS nothing changes
- [ ] #3 mise run check still fails without DOTELM_CORPUS
<!-- AC:END -->
