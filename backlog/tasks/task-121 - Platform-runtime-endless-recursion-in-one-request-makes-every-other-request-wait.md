---
id: TASK-121
title: >-
  Platform, runtime: endless recursion in one request makes every other request
  wait
status: To Do
assignee:
  - X13
created_date: '2026-12-30T22:42:00Z'
updated_date: '2026-12-31T07:59:45Z'
field_updated_at:
  labels: '2026-12-31T07:58:20.605Z'
  content: '2026-12-31T07:58:20.606Z'
  assignee: '2026-12-31T07:59:45.254Z'
labels:
  - runtime
  - platform
milestone: m-16
dependencies: []
references:
  - TASK-54
priority: medium
ordinal: 121000
workflow_history:
  - at: '2026-12-30T22:42:00Z'
    status: To Do
  - at: '2026-12-30T23:54:02Z'
    checked: {ac: [1]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A web server on .NET with dotelm 0.2.0, two cores, about 4,800 requests a second. One request a second that recurses without end gets status 500, as it should, but the other requests then wait up to 290 ms, and 1,058 ms in a program compiled ahead of time. The rate falls from 4,800 to 560 and 230 a second. An ordinary fault, a number that gets too large, 20 times a second disturbs nobody: slowest answer 1.8 ms. The cause is not known yet.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The cause is written here
- [ ] #2 The slowest of the other answers stays below 20 ms with one endless recursion a second
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
**The cause.** Recursion without end gets over 100,000 calls deep on three stacks within a few milliseconds. The fault then takes about 60 ms to leave the calls of each stack. A garbage collection in that time stops the whole program for about 70 ms, to look at every call that is left. With other requests making garbage, one collection follows another, and the fault hardly gets on between them.

**Tried and given up: no collections while the fault leaves the calls** (`GC.TryStartNoGCRegion`, only after the limit is passed). One such request a second beside ordinary ones, on .NET:

| | Now | Trial |
|---|---|---|
| Requests a second | 472 | 4,550 to 4,580 |
| Slowest answer | 460 ms | 53 to 129 ms |
| Memory after 3, 6 and 9 faults | 195, 232, 269 MB | 475, 850, 1,194 MB |

Memory grows by about 125 MB with every fault and hardly goes back, so this would trade a slow server for one that runs out of memory. A smaller share does not work: .NET's own list of the calls that a fault leaves needs more than 32 MB, and once it is used up the collections come back.

**What is left to try**

- A lower limit for requests of a web server than for other programs.
- Memory and a stack for each request in native programs, see TASK-54.

**A lower limit does not solve it either** (31 Dec, one run each). The limit stays at two further stacks, about 100,000 calls.

| Further stacks, .NET | Requests a second | Slowest answer |
|---|---|---|
| 2, as now | 454 | 327 ms |
| 1 | 562 | 325 ms |
| None | 1,514 | 174 ms |
<!-- SECTION:NOTES:END -->
