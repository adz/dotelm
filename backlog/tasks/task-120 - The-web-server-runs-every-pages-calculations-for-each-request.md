---
id: TASK-120
title: The web server runs every page's calculations for each request
status: To Do
assignee: []
created_date: '2026-12-30T22:42:00Z'
updated_date: '2026-12-30T22:50:59Z'
field_updated_at:
  content: '2026-12-30T22:50:59.189Z'
labels:
  - compiler
dependencies: []
priority: high
ordinal: 120000
workflow_history:
  - at: '2026-12-30T22:42:00Z'
    status: To Do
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
- [ ] #1 A test has a page with a fault and one without, asks for the second, and was seen failing
- [ ] #2 A handler runs only when its whole path and its method fit
- [ ] #3 A wrong method still gives 405 with the allowed methods, and the public types of Web and Web.Path stay the same
<!-- AC:END -->
