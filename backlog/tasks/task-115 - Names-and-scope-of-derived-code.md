---
id: TASK-115
title: Names and scope of derived code
status: To Do
assignee: []
created_date: '2026-12-29T13:50:04Z'
updated_date: '2026-12-31T03:17:32Z'
field_updated_at:
  labels: '2026-12-29T13:50:08.935Z'
  content: '2026-12-31T03:17:32.628Z'
labels:
  - owner-decides
milestone: m-0
dependencies: []
priority: medium
ordinal: 115000
workflow_history:
  - at: '2026-12-29T13:50:04Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Build what the decision "Names and scope of derived code" says, once it is accepted.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 Every derived name begins with the type and ends with the library, or is refused
- [ ] #2 A constructor Ok in the module does not change what derived code means
- [ ] #3 An import of derived code is not visible in the module
<!-- AC:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T13:50:08Z

> Do you agree with the decision 'Names and scope of derived code': names begin with the type and end with the library, a name that exists is refused, and derived code neither sees nor leaks names? Recommended: yes.

### Q2

Asked 2026-12-29T13:50:08Z

> Who writes lineFrom, which makes a value of a type with a rule and is not about JSON? Recommended: a small library of its own, 'deriving Make', so that nothing appears that no line asks for.
<!-- SECTION:QUESTIONS:END -->
