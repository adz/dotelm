---
id: TASK-120
title: The web server runs every page's calculations for each request
status: Done
assignee: []
created_date: '2026-12-30T22:42:00Z'
updated_date: '2026-12-30T23:02:01Z'
field_updated_at:
  content: '2026-12-30T23:02:01.653Z'
  status: '2026-12-30T23:02:01.653Z'
labels:
  - compiler
dependencies: []
priority: high
ordinal: 120000
workflow_history:
  - at: '2026-12-30T22:42:00Z'
    status: To Do
  - at: '2026-12-30T23:02:01Z'
    from: To Do
    status: Done
    checked: {ac: [1, 2, 3]}
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
For each request, `fits` in `packages/web/src/Web.elm` calls `Path.match path (handler request) asked` on every route. Elm works out arguments before the call, so a handler that takes only the request runs in full before its path has been compared. Only the calculations run: tasks of other pages are made, never carried out.

- A fault in one such page gives status 500 for every page.
- A page that calculates for 30 ms makes every other page take 30 ms longer.
- A handler with a part from the path, such as an `Int`, waits for that part. It still runs for a longer path that begins the same, because `Path.match` looks at what is left over only afterwards. This last point is read in the code, not tried.

Seen with dotelm 0.2.0. The compiler is not at fault.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 A test has a page with a fault and one without, asks for the second, and was seen failing
- [x] #2 A handler runs only when its whole path and its method fit
- [x] #3 A wrong method still gives 405 with the allowed methods, and the public types of Web and Web.Path stay the same
<!-- AC:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
The server compares path and method first, and then works out only the page that answers. `Web.Path` has one new function for this, `matchLater`; the rest of the public API is the same. A faulty page beside a good one broke six of the eight web tests before the change. Beside a page that calculates for 30 ms, another page took 31 ms before and about 1 ms after. The own small web library in `examples/web` still has the same order in `Web.post`.
<!-- SECTION:FINAL_SUMMARY:END -->
