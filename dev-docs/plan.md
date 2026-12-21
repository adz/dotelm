# Plan

Each milestone is finished when its proof passes in `mise run check`.

| | Milestone | Proof |
| --- | --- | --- |
| 1 | **Skeleton.** Projects, test runner, `mise run check` | The vendored checksums are verified by a test; a broken test fails the command |
| 2 | **Parser** | Every `.elm` file in `vendor/` parses; printing and parsing again gives the same tree; common mistakes give the expected error |
| 3 | **Checker** | Every module in `vendor/*/src` checks, given signatures for its kernel functions; wrong programs give all the expected errors, as text and structured; the speed limits below hold |
| 4 | **Core, generation and elm/core's primitives** | elm/core's own test suite passes, through a small `Test`, `Expect` and `Fuzz` written here because that library is not vendored; every overflowing `Int` operation crashes, and the cost of the check is measured. Generates IL directly: a trial of both (since removed) reloaded 22 to 24 times faster than C# compiled by Roslyn, at the same running speed |
| 5 | **The boundary** | See below |
| 6 | **The other packages:** json, bytes, url, random, time, file, http ([differences](../docs/packages.md)) | Tests against documented behaviour; http against a local server |
| 7 | **[Use from .NET](../docs/dotnet.md).** Elm projects in a .NET solution | A C# and an F# project each call Elm and supply a foreign module |
| 8 | **Incremental builds.** Generated code cached per module | After an edit inside one module, only that module is compiled again |
| 9 | **[Checks](../docs/checks.md).** Properties on any function, proved, refuted or unknown | Counterexamples run and fail in compiled code; overflow included; 1,000 fresh/cached laws beside the 100,000-line workload meet the 1 s median gate |
| 9b | **Invariants on types.** A rule stated once beside an opaque type, for every function that makes one; a review of what is promised | A new function that breaks the rule is refuted though nobody wrote a check for it; a weakened rule is the first thing the review shows; the 1 s limit below holds |
| 10 | **[Editor support](../docs/editor.md)** | A scripted language server session |
| 11 | **Serious apps**, each in its own repository | They run in real use, and what they show up is fixed here |

`vendor/elm-json/tests` is out of date with the elm/json beside it: it treats a decoding error as a `String`. It should parse, and the
checker should reject it. Milestone 4's local test support must also account for the unused `run` / `TestProgram` import from
`Test.Runner.Node` in elm/core's `Main.elm`; a local facade is sufficient, without Node, browser support or vendor edits.

Milestone 3 is divided by [task 04](tasks/04-checker.md): shared contracts/oracle first; resolution and the solver in parallel;
then inference; trusted catalog and coverage in parallel; then module interfaces, partial-parser recovery, immutable sessions
and the resident-service speed gates. Parallel builders use separate worktrees and the exact shared F# contracts, not competing stage designs.

## Speed limits

From milestone 3, tests enforce these on a generated 100,000-line app, with the compiler already running:

| Question | Limit |
| --- | --- |
| Does it type-check, after an edit inside one module? | 100 ms |
| The same, when what the module exposes changed | 500 ms |
| Does an editor show the errors of what was typed? | 100 ms |
| Is the new version running, after an edit inside one module? (milestone 8) | 100 ms |
| Do quick proofs and tests pass? (milestone 9) | 1 s |

Full proofs run off the feedback path; resident hosts schedule them, while `prove --full` is an explicit foreground request.
The implemented proof subset, budgets, trust basis and milestone 9 measurements are in [checks](../docs/checks.md). Record the machine and the measured times with each limit, and allow for noise by taking the
median of several runs. [Task 04j](tasks/04j-service-speed.md) fixes the 100,000-line workload, public-change fan-out,
client-to-complete-answer timing boundary and 31-sample gates for milestone 3. Cold checks remain the correctness reference.

## Milestone 5 decides whether the design works

Five things, each in its own project that references only the public boundary:

1. `Task`, `Clock` and `Random`, with real and simulated handlers.
2. A `Program` type with `init`, `update` and `subscriptions`.
3. A second program type of a different shape: a fixed-cycle controller with no messages.
4. A third: a small web app under `examples/`, with a web server module over ASP.NET Core, a SQLite module, and pages written as
   HTML by Elm. Its routes are a plain Elm list of typed paths and handlers. It listens on this machine only and has no sign-in.
5. One program of each, run twice with the same seed and the same inputs, giving the same result.

In the web app, one path value both matches requests and makes links, so a link with a missing or wrong argument does not compile:

```elm
customer : Path (Int -> a) a
customer =
    s "customers" </> int

routes =
    [ Web.get customer showCustomer ]      -- showCustomer : Int -> Task Problem Response

link =
    Path.link customer 42                  -- "/customers/42"
```

A test also searches the compiler for names from those modules and finds none. If any of this needs a change to the compiler,
fix the design before going on.

## How the work is divided

Each milestone has three agents, each starting fresh:

1. A **designer** reads the documents and the code, decides the approach, updates the documents it changes, and writes the task
   files. It settles open questions with a reason, and says what it rejected and why, in a sentence or two.
2. A **builder** works from a task file.
3. A **reviewer** gets the task and the change, not the builder's account of it, and tries to break it.

A designer may change a later milestone, and may correct a proof the sources show is impossible. It must name the
contradiction and preserve the strongest feasible requirement, not relax a proof because implementation is difficult.
The rules in `AGENTS.md` are not changed.

Tasks run at the same time only when neither needs the other's unfinished code.

## Not here

Hosting, storage, replay, grants, sign-in, clustering and screens. They are built on milestone 5 by other projects.
