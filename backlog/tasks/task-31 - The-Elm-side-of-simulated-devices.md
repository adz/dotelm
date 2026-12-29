---
id: TASK-31
title: The Elm side of simulated devices
status: To Do
assignee: []
created_date: '2026-12-29T12:04:26Z'
updated_date: '2026-12-29T12:56:02Z'
field_updated_at:
  content: '2026-12-29T12:56:02.639Z'
labels:
  - simulation
  - owner-decides
milestone: m-4
dependencies: []
priority: high
ordinal: 31000
workflow_history:
  - at: '2026-12-29T12:04:26Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Tests that replay one exact order of events cover time, processes, disk, network, the control loop, queues and the web server. Left: simulated devices written in Elm. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 A test uses a simulated device written in Elm
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:33Z

> May a library say in Elm how a pretend device answers, so that a test replays it in exact order? The design is shown first. Recommended: yes, as the serial line and the failing disk need it.

Answered 2026-12-29T12:56:02Z

> Asked again below, in plainer words.

### Q2

Asked 2026-12-29T12:56:02Z

> A program that reads a scale can only be tested with the real scale, or with a stand-in in C# or F#. Shall I write a short design, with an example, for writing such a stand-in in Elm, so that a test can also try late answers and a cut line? Only tests use it. Recommended: yes.
<!-- SECTION:QUESTIONS:END -->
