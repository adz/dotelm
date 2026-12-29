# Working in this repository

This is a compiler for Elm 0.19 with a prover, the `dotelm` command, and its official libraries in `packages/`. It makes
.NET assemblies and programs, and programs through C. The additions to the language are conditions, which never change what
a program does (`requires`, `ensures`, `invariant`), and `do`, `needs`, holes and texts with values
([language.md](docs/language.md)). The owner decides on every new one before it is built. Deploying, sign-in, clustering
and user interfaces belong to projects that use it.

## Before you start

The open work is in [backlog/](backlog/) as tasks, and [dev-docs/plan.md](dev-docs/plan.md) keeps the aim and what is
refused. Then read only what your change touches:

| You change | Read |
| --- | --- |
| Anything, for the first time | [architecture.md](dev-docs/architecture.md) |
| Reading Elm | [parser.md](dev-docs/parser.md) |
| Checking Elm | [checker.md](dev-docs/checker.md), [kernel-types.md](dev-docs/kernel-types.md) |
| Core, optimising, .NET output | [core.md](dev-docs/core.md), [debugging.md](dev-docs/debugging.md) |
| Native programs, or `src/DotElm.InElm` | [native.md](dev-docs/native.md) |
| Proofs | [prover.md](dev-docs/prover.md) |
| Calling .NET, tasks | [foreign-code.md](dev-docs/foreign-code.md), [boundary.md](dev-docs/boundary.md) |
| The background process, tools for agents | [protocol.md](dev-docs/protocol.md), [inspect.md](dev-docs/inspect.md) |

The compiler is written in Elm, in `src/DotElm.InElm`. It is a native program that the last good one makes, whose C is in
`last.c.gz` there. The tool around it, `src/DotElm.Cli`, is F#: it reads files, starts programs and shows answers.

If a document disagrees with the code and it is clear which is right, correct the wrong one, say so in your report and go on. Stop
only when you cannot tell and the choice matters to your task.

## Rules

1. **`vendor/` is never edited.** If vendored Elm does not compile, the compiler is wrong.
2. **The compiler has no special cases for particular effects or program shapes.** Names such as `Cmd`, `Task`, `Time`,
   `Http`, `init` and `update` must not appear in compiler code. [dev-docs/architecture.md](dev-docs/architecture.md) says how they
   work instead.
3. **Tests come first.** A bug fix starts with a test that fails. Never weaken, skip or delete a test to get a
   pass. A test may go when another one covers the same.
4. **Errors are a feature.** Each says where, what was expected, what was found and a likely fix. Error text has tests.
5. **No reflection at run time.** The compiler generates what is needed.
6. **Small public surfaces.** Each stage exposes a few functions and hides the rest.
7. **The same source gives the same output**, byte for byte.

## Code

- The compiler is Elm, the tool around it F#. The runtime library that compiled code uses is C#.
- Comments say what the code cannot: why, or a trap. They do not describe history.
- Names read without working out what they stand for: say what a thing is or a function answers; Booleans are statements.
- No single letters or private abbreviations, also in lambdas and patterns, except type parameters and short loop counters.
- One thing has one name; if a comment only explains a name, improve the name and drop the comment.
- Not long for its own sake: no types in names, no words that repeat the module.
- `mise run affected` builds and runs the tests that a change can affect. When `packages/`, `src/DotElm.InElm` or the compiler
  changes, that has to include `ElmNativeTests`.
- `mise run check` builds and tests everything, and alone covers the scores of the prover, the speed limits and installing.
  Run it once a day when something changed, and before a release. Its speed limits need the machine to itself.
- With devenv in place of mise the same tasks are `check`, `affected` and `format` ([acceptance.md](dev-docs/acceptance.md)).

## Documents

Documents describe what is true or decided now. They are not a diary.

- Change the document in the same commit as the behaviour.
- Replace what is out of date; do not add a note beside it. Git keeps the history.
- Do not add progress reports, session notes or summaries of discussions.
- Mark anything undecided **Open**, with the question.

## Git

One developer: commit to `main`. Use a separate worktree only when agents run at the same time. Commit messages say what
changed and why, with no attribution lines.

The owner wants changes published at once: push to `main` after a strict build and the tests that the change can affect,
then run all tests. A failure there is repaired before anything else.

## Tasks

- `backlog task list --plain` shows the tasks and `backlog task 12 --plain` one of them. Change them with the command
  `backlog` ([Backlog.md](https://github.com/MrLesk/Backlog.md)), never by hand.
- To Do is what comes next. What isn't ready yet, or is only an idea, is a draft and not on the board: `backlog draft list`.
  Low priority is not used.
- Take a task whose dependencies are done, and set it to In Progress in the same push that begins it, so that nobody else
  takes it too. Set it to Done with the push that finishes it.
- A task with the label `owner-decides` is not built before the owner has agreed to its design.
- Ask the owner on the task: `backlog task ask TASK-12 "…"`, one decision each, in plain words and with what you recommend.
  `backlog task list --needs-feedback` shows what has no answer yet. Read the answers before you begin.
- This repository is public. A task says nothing about people, their computers or their customers.

<!-- BACKLOG.MD GUIDELINES START -->
<!-- backlog.md-instructions-version: 2.0.0 -->
## Backlog.md

This project uses Backlog.md for tasks (plans, acceptance criteria, Q&A), drafts, milestones, docs and project decisions.

- `backlog agent-instructions` — Start here for Backlog work.
- `backlog <command> --help` — Commands and options (record changes via CLI only).
<!-- BACKLOG.MD GUIDELINES END -->
