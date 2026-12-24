# Compiler acceptance gates

The open work is in [plan.md](plan.md). These are the acceptance requirements for implemented milestones.
Each proof belongs to `mise run check`.

While you work, use `mise run affected`. It builds, and runs only the tests that your changes can affect since the last
pass. `tools/Affected` reads the built assemblies, finds all the code that each test can reach, and leaves a test out only
when none of that code changed, and none of the files that it could read. A comment, or a line that moved, affects only
the tests that read source files. Run `mise run check` before a release: only that covers the scores, the speed and
installing.

| Milestone | Proof |
| --- | --- |
| 1: Skeleton | Vendored checksums are verified by a test; a broken test fails the command |
| 2: Parser | Every vendored Elm file parses; print/parse preserves the tree; mistakes give expected errors |
| 3: Checker | Vendored sources check with kernel signatures; bad programs give all text and structured errors |
| 4: Core and primitives | elm/core's tests pass; every Int overflow crashes; overflow-check cost is measured |
| 5: Boundary | The public-boundary cases below pass |
| 6: Other packages | json, bytes, url, random, time, file and http match docs; http uses a local server |
| 7: .NET use | C# and F# projects each call Elm and supply a foreign module |
| 8: Incremental builds | An implementation edit recompiles only its module |
| 9: Checks | Counterexamples fail in compiled code, including overflow; fresh/cached throughput meets the 1 s gate |
| 9b: Type invariants | A new bad producer is refuted without a hand-written check; review shows weakened rules first |
| 10: Editor support | A scripted language-server session |

Package differences are in [packages.md](../docs/packages.md), interop in [dotnet.md](../docs/dotnet.md),
checks in [checks.md](../docs/checks.md), and editor use in [editor.md](../docs/editor.md).

## Core and checker constraints

Core tests use small local `Test`, `Expect` and `Fuzz` modules because that test library is not vendored.
The unused `run` / `TestProgram` import from `Test.Runner.Node` in elm/core's `Main.elm` needs only a local facade,
not Node, browser support or vendor edits.

`vendor/elm-json/tests` is out of date with the elm/json beside it: it treats a decoding error as a `String`.
It must parse and the checker must reject it.

Generation emits IL directly. A trial of IL and C# compiled by Roslyn, since removed, reloaded IL 22 to 24 times faster
at the same running speed. Overflow-check cost is measured.

[Task 04](tasks/04-checker.md) divides checker work: shared contracts/oracle first; resolution and solver in parallel;
then inference; trusted catalog and coverage in parallel; then module interfaces, partial-parser recovery, immutable
sessions and resident-service speed gates. Parallel builders use separate worktrees and the exact shared F# contracts,
not competing stage designs.

## Speed limits

From milestone 3, tests enforce these on a generated 100,000-line application, with the compiler already running:

| Question | Limit |
| --- | --- |
| Type-check after an edit inside one module | 100 ms |
| Type-check after the exposed interface changes | 500 ms |
| Show an edit's errors in an editor | 100 ms |
| Run the new version after an implementation edit (milestone 8) | 100 ms |
| Complete quick proofs and tests (milestones 9 and 9b) | 1 s |

Full proofs run off the feedback path; resident hosts schedule them. The CLI's full proof option runs in the foreground.
The proof subset, budgets and trust basis are in [checks.md](../docs/checks.md); milestone 9 measurements are in
[prover.md](prover.md). Record the machine and measured times for every limit; use medians to allow for noise.
[Task 04j](tasks/04j-service-speed.md) fixes the workload, public-change fan-out, client-to-complete-answer timing
boundary and 31-sample gates for milestone 3. Cold checks remain the correctness reference.

## Boundary acceptance

Each case has its own project referencing only the public boundary:

1. `Task`, `Clock` and `Random`, with real and simulated handlers.
2. A `Program` type with `init`, `update` and `subscriptions`.
3. A different program shape: a fixed-cycle controller with no messages.
4. A small web app under `examples/`, with an ASP.NET Core server module, SQLite module, and HTML written by Elm.
   Routes are a plain Elm list of typed paths and handlers. It listens only on this machine and has no sign-in.
5. One program of each kind, run twice with the same seed and inputs, produces the same result.

One path value both matches requests and makes links. A link with a missing or wrong argument must not compile.
Use `Path.s "customers" |> Path.slash Path.int` for `customer : Path (Int -> a) a`, a handler
`showCustomer : Int -> Task Problem Response`, `Web.get customer showCustomer`, and `Path.link customer 42`
producing `/customers/42`. Application libraries use named composition functions rather than declaring `</>`;
see [boundary.md](../docs/boundary.md#routes).

A test searches compiler code for names from these modules and finds none. If a boundary case needs a compiler change,
fix the design rather than add a program-specific exception.
