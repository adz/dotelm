# Working in this repository

This is a compiler from Elm 0.19 to .NET, and nothing else. The only application-language additions are `requires`,
`ensures` and `invariant`: proof conditions that never change execution. Servers, sign-in, storage, clustering and user interfaces belong
to projects that use it.

## Before you start

Read your task file in `dev-docs/tasks/`, then only the documents it names. Work from those, the code here, and the Elm sources in
`vendor/`. Do not look for earlier versions of this compiler elsewhere on the machine: this one is designed afresh on purpose.

If a document disagrees with the code and it is clear which is right, correct the wrong one, say so in your report and go on. Stop
only when you cannot tell and the choice matters to your task.

## Rules

1. **`vendor/` is never edited.** If vendored Elm does not compile, the compiler is wrong.
2. **The compiler has no special cases for particular effects or program shapes.** Names such as `Cmd`, `Task`, `Time`,
   `Http`, `init` and `update` must not appear in compiler code. [dev-docs/architecture.md](dev-docs/architecture.md) says how they
   work instead.
3. **Tests come first.** A bug fix starts with a test that fails. Never weaken, skip or delete a test to get a pass.
4. **Errors are a feature.** Each says where, what was expected, what was found and a likely fix. Error text has tests.
5. **No reflection at run time.** The compiler generates what is needed.
6. **Small public surfaces.** Each stage exposes a few functions and hides the rest.
7. **The same source gives the same output**, byte for byte.

## Code

- The compiler is F#. The runtime library that compiled code uses is C#.
- Comments say what the code cannot: why, or a trap. They do not describe history.
- Names read without working out what they stand for: say what a thing is or a function answers; Booleans are statements.
- No single letters or private abbreviations, also in lambdas and patterns, except type parameters and short loop counters.
- One thing has one name; if a comment only explains a name, improve the name and drop the comment.
- Not long for its own sake: no types in names, no words that repeat the module.
- `mise run check` builds and tests everything. It must pass before anything reaches `main`. Its speed limits need the machine to
  itself, so in a worktree beside other agents, commit once the whole test project passes; whoever merges runs the check.

## Documents

Documents describe what is true or decided now. They are not a diary.

- Change the document in the same commit as the behaviour.
- Replace what is out of date; do not add a note beside it. Git keeps the history.
- Do not add progress reports, session notes or summaries of discussions.
- Mark anything undecided **Open**, with the question.

## Git

One developer: commit to `main`. Use a separate worktree only when agents run at the same time. Commit messages say what
changed and why, with no attribution lines. Do not push unless asked.
