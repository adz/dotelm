# Plan

A milestone is finished when its acceptance proof passes in `mise run check`.
The implemented milestones' proof requirements and speed limits are in [acceptance.md](acceptance.md).

## Completed

- 1–4: skeleton, parser, checker, core generation and primitives.
- 5–8: the foreign boundary and interpreters, other Elm packages, .NET integration and incremental builds.
- 9, 9b and 10: checks, type invariants and editor support.

## Open

**11: Serious applications, each in its own repository.** Which applications will exercise the compiler in real use?
They must run in real use, and what they show up must be fixed here.

Hosting, storage, replay, grants, sign-in, clustering and screens are not part of this compiler. They are built on the
boundary by other projects.

## How the work is divided

Each milestone has three agents, each starting fresh:

1. A **designer** reads the documents and code, decides the approach, updates affected documents and writes task files.
   It settles open questions with a reason, and says what it rejected and why in a sentence or two.
2. A **builder** works from a task file.
3. A **reviewer** gets the task and change, not the builder's account of it, and tries to break it.

A designer may change a later milestone and correct a proof the sources show is impossible. It must name the
contradiction and preserve the strongest feasible requirement, not relax a proof because implementation is difficult.
The rules in `AGENTS.md` are not changed.

Tasks run at the same time only when neither needs the other's unfinished code.
