---
id: TASK-137
title: Elm and .NET files of a library side by side
status: To Do
assignee:
  - X13
created_date: '2026-12-31T09:25:39Z'
updated_date: '2026-12-31T09:25:40Z'
field_updated_at:
  content: '2026-12-31T09:25:40.176Z'
labels: []
dependencies: []
priority: medium
ordinal: 133000
workflow_history:
  - at: '2026-12-31T09:25:40Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The owner dislikes that Elm code has to be under src while the .NET code is elsewhere, and wants to stay compatible with Elm. An Elm package has to have its modules under src. Elm looks only at .elm files there, so the .NET file can stand beside the module it belongs to: src/Web.elm and src/Web.fs. An application already chooses its folders in elm.json, with source-directories. Some commands of dotelm still look in src alone.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the layout
- [ ] #2 The packages, the examples and the documents use it
- [ ] #3 Every command follows source-directories of an application
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-31T09:25:40Z

> Shall the .NET files of a library stand beside its Elm modules, in src? Recommended: yes. Elm ignores them there, so the library stays an ordinary Elm package.
<!-- SECTION:QUESTIONS:END -->
