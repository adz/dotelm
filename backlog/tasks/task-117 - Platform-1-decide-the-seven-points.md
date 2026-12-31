---
id: TASK-117
title: 'Platform 1: decide the seven points'
status: To Do
assignee:
  - X13
created_date: '2026-12-29T22:01:27Z'
updated_date: '2026-12-31T12:30:07Z'
field_updated_at:
  assignee: '2026-12-31T07:59:44.558Z'
  labels: '2026-12-31T07:58:20.035Z'
  content: '2026-12-31T12:30:07.508Z'
labels:
  - owner-decides
  - platform
milestone: m-16
dependencies: []
references:
  - >-
    backlog/decisions/A-platform-beside-the-runtime-named-connections-saved-events-reload-without-migration.md
priority: medium
ordinal: 117000
workflow_history:
  - at: '2026-12-29T22:01:27Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Start here. Go through the decision "A platform beside the runtime: named connections, saved events, reload without migration". Nothing is built before it is accepted.

The tasks of the platform have a milestone of their own, "Platform", and the label `platform`:

| Name | Task | What is to be settled |
| --- | --- | --- |
| Platform 1 | TASK-117 | The seven points of the decision |
| Platform 2 | TASK-88 | Where events are kept, and how the state is worked out from them |
| Platform 3 | TASK-118 | How an app names what it needs, and who assigns it |
| Platform 4 | TASK-119 | How a new version takes over from the old one |
| Platform, runtime | TASK-54 | Memory and a stack for each request in native programs |
| Platform, runtime | TASK-121 | One bad request must not hold up the others |
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has accepted or changed each of the seven points
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
The owner is not ready to work on the platform yet.
<!-- SECTION:NOTES:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T22:01:28Z

> Do you accept the seven points of the decision? The one that changes most is 5: no function from old state to new, the new version works out its state from saved events. Recommended: yes.
<!-- SECTION:QUESTIONS:END -->
