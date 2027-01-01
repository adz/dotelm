---
id: TASK-151
title: native for one C function in a library
status: To Do
assignee: []
created_date: '2027-01-01T21:39:42Z'
labels:
  - language
  - native
milestone: m-1
dependencies: []
references:
  - TASK-9
priority: medium
type: feature
ordinal: 147000
workflow_history:
  - at: '2027-01-01T21:39:43Z'
    status: To Do
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
An Elm function of a library calls one function of C, as a `dotnet` line calls one of .NET since TASK-9. The form is agreed there (questions 6 and 7):

```elm
import native "math.h" as Math


squareRoot : Float -> Float
squareRoot =
    pure
    dotnet System.Math.Sqrt
    native Math.sqrt
```

- `import native "…" as` is always needed, as it names the header.
- The C compiler compares the declared type with the header. Tried with gcc and the real `math.h`: a `_Generic` check in the made C passes for `sqrt` as `Float -> Float`, and stops with our own message for `Int -> Int` and for a name that the header does not have.
- What has to be linked stands once in the library's `elm.json`: `"native": { "libraries": ["sqlite3"], "sources": ["src/fast.c"] }`.
- At first with numbers and `Bool` only.

Today the compiler reads such a line and refuses it: native is not built yet. Nothing reads the compiled C as the check of `pure` reads .NET code, so what `pure` needs there has to be decided first.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 A library calls sqrt of math.h through a native line, in a program made with gcc and with clang
- [ ] #2 A declared type that the header does not have, and a name that it does not have, are errors that show the line in the Elm module
- [ ] #3 A program that uses a function without a line for its platform is refused, with the name of the function
- [ ] #4 The libraries and C files under "native" in elm.json are linked
- [ ] #5 It is decided and tested what pure needs on a native line, where no compiled code is checked
<!-- AC:END -->
