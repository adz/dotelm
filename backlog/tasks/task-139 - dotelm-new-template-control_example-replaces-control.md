---
id: TASK-139
title: dotelm new --template control_example replaces --control
status: Done
assignee:
  - Duo
created_date: '2026-12-31T13:20:15Z'
updated_date: '2026-12-31T13:43:07Z'
field_updated_at:
  status: '2026-12-31T13:43:07.808Z'
  content: '2026-12-31T13:43:07.808Z'
labels:
  - tools
dependencies: []
priority: high
type: enhancement
ordinal: 135000
workflow_history:
  - at: '2026-12-31T13:20:15Z'
    status: In Progress
  - at: '2026-12-31T13:43:07Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 2, 3, 4]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The owner wants a starting project to be named, and not to have a flag of its own: `dotelm new tank --template control_example` makes what `dotelm new tank --control` made. `--control` goes away and has no second name, so that there is one way to say it. The name says that the project is an example, to be changed for equipment of one's own. A project without `--template` stays as it is.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 dotelm new DIR --template control_example makes the control program with the pretend tank
- [x] #2 --control is refused, and the message names --template control_example
- [x] #3 A template that does not exist is refused, and the message names those that do
- [x] #4 Help, documents, the instructions for agents, scripts and tests use the new form, and --control is named nowhere else
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
dotelm new DIR --template control_example makes the control program, in either order of the arguments. --control gives the usage line, which names the new form, and an unknown template is told by its name together with the one that exists. A project that dotelm made before is not touched. The release 0.2.0 still has --control, so documents of a release and the tool agree only from the next one.
<!-- SECTION:FINAL_SUMMARY:END -->
