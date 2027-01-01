---
id: TASK-9
title: foreign for one function from .NET or C
status: Done
assignee:
  - Duo
created_date: '2026-12-29T12:04:23Z'
updated_date: '2027-01-01T21:39:43Z'
field_updated_at:
  status: '2027-01-01T21:39:43.301Z'
  assignee: '2026-12-31T12:24:25.914Z'
  labels: '2026-12-29T12:41:37.725Z'
  content: '2027-01-01T21:39:43.302Z'
labels:
  - language
  - native
milestone: m-1
dependencies: []
references:
  - TASK-126
  - TASK-151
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
  - at: '2026-12-31T13:58:38Z'
    checked: {ac: [2, 3, 5]}
  - at: '2027-01-01T13:16:08Z'
    checked: {ac: [4]}
  - at: '2027-01-01T21:39:43Z'
    from: In Progress
    status: Done
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
A function of .NET or C is called from a single Elm function, and the compiler compares the declared type with the real one. The first use is reading files through Axial.

### The agreed form

```elm
import dotnet System.IO.File as File
import native "math.h" as Math


squareRoot : Float -> Float
squareRoot =
    pure
    dotnet System.Math.Sqrt
    native Math.sqrt


exists : String -> Task DotnetError Bool
exists =
    dotnet File.Exists
```

| Part | Meaning |
| --- | --- |
| `dotnet`, `native` | One line for each platform. A program that uses a function without a line for its platform is refused |
| `pure` | Has to stand there when the function gives no `Task` |
| `import dotnet … as` | Only a short name. The full name works without it |
| `import native "…" as` | Always needed, as it names the header. The C compiler compares the type with it |
| `"native"` in `elm.json` | The libraries to link, and own C files |

- Only a library may have these lines. The words have a meaning only there, and are ordinary names elsewhere.
- .NET is built first. C comes later, at first with numbers and `Bool` only.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The owner has agreed to the design
- [x] #2 One .NET function is called through foreign
- [x] #3 The compiler checks the declared type against the type .NET has
- [x] #4 A foreign function that gives no Task is an error, unless its declaration says pure
- [x] #5 dotelm effects lists every function that says pure
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Agreed on 31 Dec: a foreign function must give a `Task`. The only way out is the word `pure` in its declaration, so that every such claim can be seen. It holds for libraries written by hand too, where nothing asks for the claim now. How far the claim itself can be checked is a task of its own.

Agreed on 31 Dec: the form of question 6 for .NET. `dotnet` and `native` stand in the function, `pure` below the `=`, and only a library may have them. Questions 2 to 5 are replaced by it. How `native` names a header is question 7.

Tried on 31 Dec with gcc and the real `math.h`: a `_Generic` check in the made C passes for `sqrt` as `Float -> Float`, and stops with our own message for `Int -> Int` and for a name the header does not have.

The owner confirmed on 31 Dec that the form in the description is the one that counts, headers included. Questions 2 to 5 were steps on the way.

The .NET part is on main since 31 Dec: `dotnet`, `dotnet new`, `import dotnet … as`, `pure` required without a `Task`, the comparison with the .NET signature, and the claims in `dotelm effects`. A property is named as a method is, so `dotnet get` of the first version is gone (question 8). The code for the lines is built for .NET 8 unless the library's own project is newer. A line outside a library is one error that says to put the function in a library.

A `dotnet` line can also name a function of Axial. Its `Flow` becomes a `Task` that can be stopped. The error is a custom type of the same module with the cases of the F# union: Elm hands the cases to the made C# as functions, and dotelm compares them when it builds, so nothing is looked up at run time. The environment is a service of the host, and `dotelm/filesystem` gives its disk as `IHasFileSystem`. The first use is `examples/axial`, a library without .NET code of its own, with tests on Axial's pretend disk.

A function in a `foreign module` written by hand says `pure` too (question 9): a definition with only that word, right below the signature. Without it, and without an answer that describes work (`Task`, `Cmd` or `Sub`), it is an error, and so is `pure` on one that describes work. `dotelm bind` writes the claims, and `dotelm effects` lists them for the modules that a program has.

When the check cannot tell whether a function is pure, that is an error (B003) until the reason stands behind the word (question 10): `pure "It only reads its text"`. Only to silence the warning would have hidden real effects: `Dns.GetHostName`, `Environment.CurrentManagedThreadId` and `Thread.GetCurrentProcessorId` gave no more than B003. They are effects that the check knows now (B002). A reason allows no effect that was found, and `dotelm effects` shows a function with one as unchecked. It holds for `dotnet` lines, for foreign modules written by hand and for `pureBecause` in a list for `dotelm bind`.

`native` for C is TASK-151. Until then the compiler refuses such a line and says that it is not built yet.
<!-- SECTION:NOTES:END -->

## Final Summary

<!-- SECTION:FINAL_SUMMARY:BEGIN -->
A library calls one member of .NET from an Elm function: `dotnet`, `dotnet new` and `import dotnet … as`, with the declared type compared with the one .NET has. A function of Axial works too. What gives no `Task` has to say `pure`, which is checked in the compiled code, and needs a reason where the check cannot tell. `dotelm effects` lists every such claim. The part for C is TASK-151.
<!-- SECTION:FINAL_SUMMARY:END -->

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

Answered 2026-12-31T09:26:06Z by X13

> Replaced. The agreed form is in the description.

### Q3

Asked 2026-12-31T08:51:38Z

> This replaces question 2, which had an uglier form. Is this how a single foreign function should look? Recommended: yes.
>
> ```elm
> readAllText : String -> Task FileError String
> readAllText =
>     foreign Axial.FileSystem.FileSystem.readAllText
>
>
> larger : Int -> Int -> Int
> larger =
>     pure
>     foreign System.Math.Max
> ```
>
> It is an ordinary signature and definition. `pure` stands right below the `=`, where `needs` and `requires` stand too. The meaning is as in question 2: the type is compared with the one .NET has, without a Task it must say pure, and only a library may have it.

Answered 2026-12-31T09:26:06Z by X13

> Replaced. The agreed form is in the description.

### Q4

Asked 2026-12-31T08:53:00Z

> This replaces question 3 and adds imports. Is this how foreign functions should look? Recommended: yes.
>
> ```elm
> import foreign Axial.FileSystem.FileSystem as Files
> import foreign System.Math as Math
>
>
> readAllText : String -> Task FileError String
> readAllText =
>     foreign Files.readAllText
>
>
> larger : Int -> Int -> Int
> larger =
>     pure
>     foreign Math.Max
> ```
>
> An import names one class or module, with `as`, as in Elm. The full name works without an import too.

Answered 2026-12-31T09:26:06Z by X13

> Replaced. The agreed form is in the description.

### Q5

Asked 2026-12-31T08:54:27Z

> This replaces question 4: the import now names the platform. Is this how foreign functions should look? Recommended: yes.
>
> ```elm
> import dotnet System.Math as Math
> import c "math.h" as CMath
>
>
> squareRoot : Float -> Float
> squareRoot =
>     pure
>     foreign Math.Sqrt
>     foreign CMath.sqrt
> ```
>
> One line for each platform that the function supports. The compiler takes the line of the platform it builds for. A program that uses a function without such a line is refused, and the error names the function and the platform. Every foreign name comes from an import. .NET is built first, and C later.

Answered 2026-12-31T09:24:53Z

> Yes

Answered 2026-12-31T09:26:07Z by X13

> Replaced. The agreed form is in the description.

### Q6

Asked 2026-12-31T08:59:01Z

> This replaces question 5: the word for the platform stands in the function, and an import is only for short names. Is this how foreign functions should look? Recommended: yes.
>
> ```elm
> import dotnet System.IO.File as File
>
>
> squareRoot : Float -> Float
> squareRoot =
>     pure
>     dotnet System.Math.Sqrt
>     native sqrt
>
>
> exists : String -> Task DotnetError Bool
> exists =
>     dotnet File.Exists
> ```
>
> `dotnet` and `native` take the place of `foreign`, one line for each platform. They have a meaning only there, below the `=` in a library, and stay ordinary names elsewhere. How `native` names a header is decided when C is built.

Answered 2026-12-31T09:24:38Z

> Yes

### Q7

Asked 2026-12-31T09:01:18Z

> Is this how C headers should work? Recommended: yes.
>
> ```elm
> import native "math.h" as Math
> import native "sqlite3.h" as Sqlite
>
>
> squareRoot : Float -> Float
> squareRoot =
>     pure
>     dotnet System.Math.Sqrt
>     native Math.sqrt
> ```
>
> A `native` name always comes from an import with its header, because a name in C does not say where it is from. The C compiler compares the type with the header. What has to be linked stands once in the `elm.json` of the library: `"native": { "libraries": ["sqlite3"], "sources": ["src/fast.c"] }`. First only numbers and Bool.

Answered 2026-12-31T09:24:13Z

> Yes

### Q8

Asked 2026-12-31T12:51:16Z

> May a `dotnet` line also make an object and read a property? The branch has two words for it that the agreed form does not have: `dotnet new Class` and `dotnet get Class.Property`. Recommended: keep `new`, and drop `get`, because a class never has a property and a method of the same name, so the plain line is clear.
>
> ```elm
> builder : String -> Builder
> builder =
>     pure
>     dotnet new System.Text.StringBuilder
>
>
> length : String -> Int
> length =
>     pure
>     dotnet System.String.Length
> ```

Answered 2026-12-31T12:54:23Z

> Keep new, drop get

### Q9

Asked 2026-12-31T12:51:16Z

> How does a function in a `foreign module`, written by hand, say that it is pure? It has no body today, so there is no place for the word. Recommended: a body with only `pure`. Without a `Task` and without this body it is an error.
>
> ```elm
> foreign module Money exposing (Money, add, load)
>
>
> type Money
>
>
> add : Money -> Money -> Money
> add =
>     pure
>
>
> load : String -> Task String Money
> ```

Answered 2027-01-01T13:16:08Z

> Yes, require it

### Q10

Asked 2026-12-31T12:51:16Z

> Where does the reason stand when the check cannot tell whether a function is pure? A list for `dotelm bind` has `pureBecause` for it, and a `dotnet` line has no place, so its warning would come back with every command. Recommended: a text behind the word, which silences only this warning and never an effect that was found.
>
> ```elm
> escape : String -> String
> escape =
>     pure "It only reads its text"
>     dotnet System.Text.RegularExpressions.Regex.Escape
> ```

Answered 2027-01-01T14:21:14Z

> Yes, error without a reason
<!-- SECTION:QUESTIONS:END -->
