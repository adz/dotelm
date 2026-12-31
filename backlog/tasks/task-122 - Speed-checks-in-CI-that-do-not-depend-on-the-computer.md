---
id: TASK-122
title: Speed checks in CI that do not depend on the computer
status: In Progress
assignee: []
created_date: '2026-12-30T22:59:31Z'
updated_date: '2026-12-31T06:22:14Z'
field_updated_at:
  content: '2026-12-31T06:22:14.569Z'
  status: '2026-12-31T06:22:14.569Z'
labels:
  - tests
  - speed
milestone: m-9
dependencies: []
priority: high
ordinal: 1000
workflow_history:
  - at: '2026-12-30T22:59:31Z'
    status: To Do
  - at: '2026-12-31T06:22:14Z'
    from: To Do
    status: In Progress
    checked: {ac: [2]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The speed programs in `tests/DotElm.Speed` run only in the full check on one computer. The computers of GitHub differ and are shared, so a limit in milliseconds fails there by chance. These would hold there:

| Check | How | Fails when |
|---|---|---|
| Memory made for each web request, and for each step of the ten programs | Counted, not timed | It grows by more than 10% |
| Elm beside the same program in C# | Both in the same run, as a ratio | The ratio gets 1.5 times worse |
| One request beside trouble: a fault, a slow page, endless recursion | Slowest answer with trouble, divided by that without | It passes a limit for each case |
| 2,000 waiting requests | Memory for each | It grows by more than 10% |

They take about a minute together and run beside the tests of a release. Milliseconds, 99% and slowest answers are written on the page of the run, but decide nothing.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The four checks run in CI in about a minute and tell the numbers on the page of the run
- [x] #2 Each was seen failing with a deliberate slowdown
- [ ] #3 Ten runs on unchanged code all pass
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Depends on nothing. The step that downloads language data for letters in release.yml may be needless since 0053ebe; to be proved here.

Made: `DotElm.Speed steady`, about 52 seconds, and a job `speed` in the release workflow. Each check was seen failing with a deliberate slowdown. Ten unchanged runs passed on one computer; whether the limits hold on GitHub's is still to be seen.
<!-- SECTION:NOTES:END -->
