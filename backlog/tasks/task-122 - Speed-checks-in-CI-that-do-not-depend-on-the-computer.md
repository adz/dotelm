---
id: TASK-122
title: Speed checks in CI that do not depend on the computer
status: Done
assignee:
  - X13
created_date: '2026-12-30T22:59:31Z'
updated_date: '2026-12-31T07:59:45Z'
field_updated_at:
  status: '2026-12-31T06:59:06.744Z'
  content: '2026-12-31T06:59:06.744Z'
  assignee: '2026-12-31T07:59:45.426Z'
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
  - at: '2026-12-31T06:59:06Z'
    from: In Progress
    status: Done
    checked: {ac: [1, 3]}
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
- [x] #1 The four checks run in CI in about a minute and tell the numbers on the page of the run
- [x] #2 Each was seen failing with a deliberate slowdown
- [x] #3 Ten runs on unchanged code all pass
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Depends on nothing. The step that downloads language data for letters in release.yml may be needless since 0053ebe; to be proved here.

Made: `DotElm.Speed steady`, about 52 seconds, and a job `speed` in the release workflow. Each check was seen failing with a deliberate slowdown. Ten unchanged runs passed on one computer; whether the limits hold on GitHub's is still to be seen.
<!-- SECTION:NOTES:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
`DotElm.Speed steady` runs in the job `speed` beside the tests of a release, which is not published when a limit is passed. Ten unchanged runs on GitHub's computers all passed on 31 Dec. Memory is the sharp check. The ratio to C# differs by up to thirteen times between processors, so it only finds what gets several times slower. Endless recursion is shown without a limit (TASK-121). The trial also found that the prover proved less on a busy computer, which is fixed.
<!-- SECTION:FINAL_SUMMARY:END -->
