---
id: DRAFT-7
title: Scans that are never late
status: Draft
assignee: []
created_date: '2026-12-29T12:04:27Z'
updated_date: '2026-12-29T12:27:55Z'
field_updated_at:
  status: '2026-12-29T12:27:55.350Z'
  content: '2026-12-29T12:27:55.350Z'
labels:
  - control
milestone: m-5
dependencies: []
priority: medium
ordinal: 48000
workflow_history:
  - at: '2026-12-29T12:04:27Z'
    status: To Do
  - at: '2026-12-29T12:27:55Z'
    from: To Do
    status: Later
  - at: '2026-12-29T12:31:05Z'
    from: Later
    status: Draft
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Scans are never late. In order, each only if the one before is not enough: record how late the scans of a real control program are for a day on a busy computer; real-time Linux with a processor core for the loop; a small watchdog that makes outputs safe when the loop goes quiet; native code for the scan alone with one block of memory per scan and no clean-up. None of it replaces a safety PLC or an interlock where people can be hurt.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The steps are done in order until scans stay on time
<!-- AC:END -->
