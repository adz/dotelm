---
id: TASK-9
title: foreign for one function from .NET or C
status: In Progress
assignee:
  - X13
created_date: '2026-12-29T12:04:23Z'
updated_date: '2026-12-31T08:44:18Z'
field_updated_at:
  status: '2026-12-31T08:43:51.569Z'
  assignee: '2026-12-31T07:59:43.696Z'
  labels: '2026-12-29T12:41:37.725Z'
  content: '2026-12-31T08:44:18.335Z'
labels:
  - language
  - native
milestone: m-1
dependencies: []
references:
  - TASK-126
priority: high
ordinal: 9000
workflow_history:
  - at: '2026-12-29T12:04:23Z'
    status: To Do
  - at: '2026-12-29T12:41:37Z'
    checked: {ac: [1]}
  - at: '2026-12-31T08:43:51Z'
    from: To Do
    status: In Progress
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Add foreign for one function from .NET or C. The compiler compares the declared type with the type .NET itself has. The first use is reading files through Axial. The owner decides the design before anything is built.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [ ] #2 One .NET function is called through foreign
- [ ] #3 The compiler checks the declared type against the type .NET has
- [ ] #4 A foreign function that gives no Task is an error, unless its declaration says pure
- [ ] #5 dotelm effects lists every function that says pure
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Agreed on 31 Dec: a foreign function must give a `Task`. The only way out is the word `pure` in its declaration, so that every such claim can be seen. It holds for libraries written by hand too, where nothing asks for the claim now. How far the claim itself can be checked is a task of its own.
<!-- SECTION:NOTES:END -->

## Questions & answers

<!-- SECTION:QUESTIONS:BEGIN -->
### Q1

Asked 2026-12-29T12:25:33Z

> May foreign stand before a single function, with its type compared with the one in .NET? The first use is reading a file through Axial. Recommended: yes. It replaces the separate foreign modules.

Answered 2026-12-29T12:31:56Z

> Yes

### Q2

Asked 2026-12-31T08:44:18Z

> Is this how a single foreign function should look? Recommended: yes.
>
> ```elm
> foreign readAllText : String -> Task FileError String
>     = dotnet Axial.FileSystem.FileSystem.readAllText
>
> foreign pure larger : Int -> Int -> Int
>     = dotnet System.Math.Max
> ```
>
> The line below names the .NET function, and the compiler reads its type there. Without a Task the declaration must say pure. As now, only a library may have such lines, and a program cannot.
<!-- SECTION:QUESTIONS:END -->
