---
id: TASK-84
title: Silence on a serial line in the message grammar
status: To Do
assignee: []
created_date: '2026-12-29T12:04:31Z'
updated_date: '2026-12-31T12:30:07Z'
field_updated_at:
  content: '2026-12-31T12:30:07.115Z'
labels:
  - messages
milestone: m-10
dependencies: []
priority: medium
ordinal: 84000
workflow_history:
  - at: '2026-12-29T12:04:31Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The rest of the message grammar: silence on a serial line (untilSilence). The grammar already has marks, escaping and numbers as text. See dev-docs/message-grammar.md.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A message frame can end on silence on a serial line
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Waits for the decision on TASK-138, which may replace this grammar.
<!-- SECTION:NOTES:END -->
