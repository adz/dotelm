---
id: TASK-119
title: Replace a running app without dropping its connections
status: To Do
assignee: []
created_date: '2026-12-29T22:01:29Z'
updated_date: '2026-12-31T03:17:33Z'
field_updated_at:
  content: '2026-12-31T03:17:33.011Z'
labels: []
milestone: m-11
dependencies:
  - TASK-117
  - TASK-88
  - TASK-118
priority: medium
ordinal: 119000
workflow_history:
  - at: '2026-12-29T22:01:30Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The new version starts beside the old one, works out its state from saved events, and takes over when it has caught up.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Requests during the switch are all answered, by one version or the other
- [ ] #2 When the new version fails, the old one goes on
- [ ] #3 Tried in the simulator with a power cut at any moment
<!-- AC:END -->
