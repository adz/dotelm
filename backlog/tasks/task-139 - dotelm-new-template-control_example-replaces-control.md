---
id: TASK-139
title: dotelm new --template control_example replaces --control
status: In Progress
assignee:
  - Duo
created_date: '2026-12-31T13:20:15Z'
labels:
  - tools
dependencies: []
priority: high
type: enhancement
ordinal: 135000
workflow_history:
  - at: '2026-12-31T13:20:15Z'
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The owner wants a starting project to be named, and not to have a flag of its own: `dotelm new tank --template control_example` makes what `dotelm new tank --control` made. `--control` goes away and has no second name, so that there is one way to say it. The name says that the project is an example, to be changed for equipment of one's own. A project without `--template` stays as it is.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 dotelm new DIR --template control_example makes the control program with the pretend tank
- [ ] #2 --control is refused, and the message names --template control_example
- [ ] #3 A template that does not exist is refused, and the message names those that do
- [ ] #4 Help, documents, the instructions for agents, scripts and tests use the new form, and --control is named nowhere else
<!-- AC:END -->
