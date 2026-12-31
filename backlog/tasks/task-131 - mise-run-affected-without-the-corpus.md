---
id: TASK-131
title: mise run affected without the corpus
status: In Progress
assignee:
  - Duo
created_date: '2026-12-31T05:04:06Z'
updated_date: '2026-12-31T08:08:38Z'
field_updated_at:
  assignee: '2026-12-31T07:59:48.207Z'
  status: '2026-12-31T08:08:38.517Z'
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
