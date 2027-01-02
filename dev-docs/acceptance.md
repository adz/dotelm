# Compiler acceptance gates

## The tools

With **mise**: `mise trust`, `mise install`, `scripts/restore-z3.sh` and `scripts/restore-elm-format.sh`. gcc and Python 3
come from the system.

With **[devenv](https://devenv.sh)**, on NixOS or any Linux with Nix: `devenv shell`, or direnv after `direnv allow`. It
brings every tool, and links z3 and elm-format into `tools/`. `mise run check`, `mise run affected` and `mise run format`
are `check`, `affected` and `format` there, and run the same scripts. `devenv test` checks that the versions are those that
the repository names.

`flake.nix` makes dotelm itself for users of Nix, without a network. `nix/tools.nix` has the versions that it shares with
`devenv.nix`, and `nix/packages.json` the .NET packages it needs. After a change of a version in `Directory.Packages.props`
or of the .NET SDK, run `scripts/nix-packages.sh`. `nix flake check` makes the package and tries it on a new project. The
full check does not do that, so run it before a release.

Either way, `dotnet tool restore` once brings the formatters for F# and C#, and Dafny for `DafnyTests`. The scores and
one formatter test read the setting `DOTELM_CORPUS`, a folder that is not part of this repository. It stays out of git,
in `mise.local.toml` or `devenv.local.nix`; ask the owner for it.

## The gates

The open work is in [../backlog/](../backlog/). These are the requirements for what is built.
Each proof belongs to `mise run check`.

While you work, use `mise run affected`. It builds, and runs only the tests that your changes can affect since the last
pass. `tools/Affected` reads the built assemblies, finds all the code that each test can reach, and leaves a test out
only when none of that code changed, and none of the files that it could read. One that starts the tool reaches what
answers the commands that it names (`commands` in `tools/Affected/Program.fs`), and everything when it reads a page or a
script, which can name others. A comment, or a line that moved, affects only the tests that read source files. What
passed is remembered in the shared Git folder, also when another test failed, so neither the next run nor another
worktree with the same code repeats it. A test that needs `DOTELM_CORPUS` is left out and named where that setting is
missing. `mise run check` still fails there.

Tests that go through every Elm file of the repository, or of the corpus, look only at files they have not seen pass
(`SeenBefore.fs`). Everything else that the answer depends on counts too, such as the grammar or the parser.
`scripts/forget-seen.sh` makes them look at all files again, and `mise run check` begins its tests with that.

Tests share what takes long to start. One set of solvers and of processes that run rules serves all proofs
(`Proofs.fs`), and the small programs of a group of tests are modules of a few projects (`Together.fs`). The slowest
classes begin first, or one of them would go on alone at the end. What is shared ends after the last test
(`WholeRun.fs`). Modules of tests run side by side, and in one with `SideBySide` its own tests do too. A test that goes
through many seeds can do so with `Libraries.sideBySide`. In the collection `serial` a test runs alone, at the end, where
every second counts for the whole run, so only what measures time or changes the whole process belongs there.

Run `mise run check` before a release: only that covers the scores, local speed limits and installing.

### The Elm test suite

`mise run elm-suite` runs the 1,547 programs of the public [Elm test suite](https://github.com/eco-lang/elm-test-suite)
with `dotelm run`, as anybody would. It is not in `mise run check`, because it takes 9 minutes on 4 cores. A release runs
it with the package for Linux.

- **What differs** has to be in [differences.txt](../tools/ElmSuite/differences.txt), under its reason. A new difference
  fails, and so does one that became another or is gone.
- **Ports, flags and elm/browser** need a host. Programs with these are counted by themselves.
- **Errors** are compared by their kind, such as a type that is wrong. dotelm has words of its own.
- **Most programs of the suite are pages,** which nothing runs. A small module beside each works its page out.
- **Some of them only:** `mise run elm-suite WideRecord` runs those with this in their name.
- **Another dotelm:** `scripts/elm-suite.sh --dotelm FILE`.

`scripts/elm-suite.sh` names the commit of the suite and fetches it into the user's cache. With a newer commit, judge each
new difference: a fault of dotelm becomes a task, and the reason in the list names it.

### A release

Give `Directory.Build.props`, `Mcp.fs` and the lock files the new version, write the text of the release page in
`dev-docs/releases/`, and push a tag with the same version, such as `v0.1.0`.
`.github/workflows/release.yml` then runs the tests, but for the one that needs the corpus. It makes the packages for
Linux and Windows, unpacks each on its own system, asks all of them the same (`scripts/answers.sh`), and upgrades them.
It wraps the same packages as a .NET tool (`scripts/wrap-nuget.sh`), and installs and runs that on each system too.
It publishes them when the tests, the [Elm test suite](#the-elm-test-suite) and the
[release speed checks](../docs/running-speed.md#release-speed-checks) pass and the answers are the same. Started by hand
on GitHub, or by `git push origin HEAD:try-release`, it does all that and publishes nothing.

### Trying things on Windows

`git push origin HEAD:try-windows` asks the questions of `scripts/windows/questions.sh` on real Windows, from Git Bash,
PowerShell and cmd (`.github/workflows/windows.yml`). It goes on after a wrong answer, and each is told on the page of the
run. A package whose sources did not change is used again. The same script asks a dotelm on Linux. What is found there
gets a test, or a question in `scripts/answers.sh`, which a release has to pass.

### What each part has

| Part | Proof |
| --- | --- |
| 1: Skeleton | Vendored checksums are verified by a test; a broken test fails the command |
| 2: Parser | Every vendored Elm file parses; print/parse preserves the tree; mistakes give expected errors |
| 3: Checker | Vendored sources check with kernel signatures; bad programs give all text and structured errors |
| 4: Core and primitives | elm/core's tests pass; every Int overflow crashes; overflow-check cost is measured |
| 5: Boundary | The public-boundary cases below pass |
| 6: Other packages | json, bytes, url, parser, regex, html, random, time, file, http match docs; http uses a server |
| 7: .NET use | C# and F# projects each call Elm and supply a foreign module |
| 8: Incremental builds | An unchanged program starts without being made again, and any change makes it again |
| 9: Checks | Counterexamples fail in compiled code, including overflow; 1,000 rules are proved within the limits below |
| 9b: Type invariants | A new bad producer is refuted without a hand-written check; review shows weakened rules first |
| 10: Editor support | A scripted language-server session |

Package differences are in [packages.md](../docs/packages.md), interop in [dotnet.md](../docs/dotnet.md),
checks in [checks.md](../docs/checks.md), and editor use in [editor.md](../docs/editor.md).

## Core and checker constraints

elm/core's own tests use the small `Test`, `Expect` and `Fuzz` modules in `tests/elm/support`, not elm-explorations/test.
The unused `run` / `TestProgram` import from `Test.Runner.Node` in elm/core's `Main.elm` needs only a local facade,
not Node, browser support or vendor edits.

`vendor/elm-json/tests` is out of date with the elm/json beside it: it treats a decoding error as a `String`.
It must parse and the checker must reject it.

Generation emits IL directly. A trial of IL and C# compiled by Roslyn, since removed, reloaded IL 22 to 24 times faster
at the same running speed. Overflow-check cost is measured.

## Speed limits

`tests/DotElm.Speed` enforces these on a generated 100,000-line application, with the compiler already running. Every
answer checks the whole program, so most of the time goes with its size and not with the edit. The goal is 100 ms after an
edit, which needs a compiler that keeps what it worked out.

| Question | Limit |
| --- | --- |
| Type-check after an edit inside one module | 500 ms |
| Type-check after the exposed interface changes | 500 ms |
| Show an edit's errors in an editor | 500 ms |
| Run the new version after an implementation edit | 1.2 s |
| Prove 1,000 rules that need the solver, for the first time | 5 s |
| The same after an edit that changes none of them | 1 s |

`DotElm.Speed memory` asks the compiler, each time in a new process, about the same application, and fails when one
question takes more memory than this:

| Question | Limit |
| --- | --- |
| Type-check everything, list the modules, or write the documentation | 400 MB |
| Write the .NET program | 600 MB |

Full proofs run off the feedback path; resident hosts schedule them. The CLI's full proof option runs in the foreground.
The proof subset, budgets and trust basis are in [checks.md](../docs/checks.md); measurements are in
[prover.md](prover.md). Record the machine and measured times for every limit; use medians to allow for noise.
The time runs from a client's request to its complete answer, over 9 samples. Cold checks remain the correctness reference.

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
see [web.md](../docs/web.md).

A test searches compiler code for names from these modules and finds none. If a boundary case needs a compiler change,
fix the design rather than add a program-specific exception.
