# Plan

Each milestone is finished when its proof passes in `mise run check`.

| | Milestone | Proof |
| --- | --- | --- |
| 1 | **Skeleton.** Projects, test runner, `mise run check` | The vendored checksums are verified by a test; a broken test fails the command |
| 2 | **Parser** | Every `.elm` file in `vendor/` parses; printing and parsing again gives the same tree; common mistakes give the expected error |
| 3 | **Checker** | Every vendored module checks, given signatures for its kernel functions; a set of wrong programs gives the expected errors |
| 4 | **Core, generation and elm/core's primitives** | elm/core's own test suite passes; every overflowing `Int` operation crashes, and the cost of the check is measured |
| 5 | **The boundary** | See below |
| 6 | **The other packages:** json, bytes, url, random, time, file, http | Tests against documented behaviour; http against a local server |
| 7 | **Use from .NET.** Elm projects in a .NET solution | A C# and an F# project each call Elm and supply a foreign module |
| 8 | **Speed.** Incremental builds, cached per module, then per function | Types under 100 ms after an edit in a 100,000-line app |
| 9 | **Checks.** Properties on any function, proved, refuted or unknown | Counterexamples run and fail in compiled code; overflow included |
| 10 | **Editor support** | A scripted language server session |

## Milestone 5 decides whether the design works

Four things, each in its own project that references only the public boundary:

1. `Task`, `Clock` and `Random`, with real and simulated handlers.
2. A `Program` type with `init`, `update` and `subscriptions`.
3. A second program type of a different shape: a fixed-cycle controller with no messages.
4. One program of each, run twice with the same seed and giving the same result.

A test also searches the compiler for names from those modules and finds none. If any of this needs a change to the compiler,
fix the design before going on.

## How the work is divided

One agent builds a task and another reviews it. Each starts fresh, from the task file. The reviewer gets the task and the
change, not the builder's account of it.

Tasks run at the same time only when neither needs the other's unfinished code.

## Not here

Hosting, storage, replay, grants, sign-in, clustering and screens. They are built on milestone 5 by other projects.
