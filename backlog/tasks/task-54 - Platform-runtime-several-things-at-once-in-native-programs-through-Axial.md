---
id: TASK-54
title: 'Platform, runtime: several things at once in native programs through Axial'
status: To Do
assignee:
  - X13
created_date: '2026-12-29T12:04:28Z'
updated_date: '2026-12-31T07:59:45Z'
field_updated_at:
  labels: '2026-12-31T07:58:20.484Z'
  content: '2026-12-31T07:58:20.484Z'
  assignee: '2026-12-31T07:59:45.083Z'
labels:
  - native
  - axial
  - owner-decides
  - platform
milestone: m-16
dependencies: []
references:
  - TASK-121
priority: medium
ordinal: 54000
workflow_history:
  - at: '2026-12-29T12:04:28Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Several things at once in native programs through Axial, as the trial of 29 Dec showed is possible. The owner decides the design before anything is built.

### Point for the design: memory and a stack for each request

Proposed on 31 Dec, not agreed. Each request, or other work that runs beside others, gets its own memory and its own stack, as a process has in Erlang.

| | .NET today | Native, with memory for each request |
|---|---|---|
| Recursion without end | Can stop the whole program at each collection (TASK-121) | Holds up only its own request, if work shares the cores fairly |
| End of a request | Its garbage waits for a collection | Its memory goes back at once |
| Limit | One for all | Can be set for each request |

Native programs already take memory in a row and copy what is kept between two steps, and data never changes, so requests can read the same data without locks.

To be settled:

- What outlives a request, such as a cache: copied out or kept in a shared place, and when it can go.
- A failure ends only its request, and closes its files and connections.
- Fairness: compiled code has to give way during a long calculation.
- Axial compiled ahead of time keeps .NET's collector, so this covers only the Elm side.

First step: one small server that shows it, measured beside the same server on .NET.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The owner has agreed to the design
- [ ] #2 A native program runs several works at once through Axial
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:34Z

> May native programs get waiting and several things at once by using Axial, compiled ahead of time? The trial added 3.7 MB and 1.75 microseconds for each effect. Recommended: yes, rather than writing that part again in C.

Answered 2026-12-30T13:13:46Z

> Yes as first cut
<!-- SECTION:QUESTIONS:END -->
