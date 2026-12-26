# Plan

A milestone is finished when its acceptance proof passes in `mise run check`.
The implemented milestones' proof requirements and speed limits are in [acceptance.md](acceptance.md).

## Completed

- 1–4: skeleton, parser, checker, core generation and primitives.
- 5–8: the foreign boundary and interpreters, other Elm packages, .NET integration and incremental builds.
- 9, 9b and 10: checks, type invariants and editor support.

## Open

Native programs, without .NET, are the newest direction: [native.md](native.md) says where that is and what comes next.

The aim is the simplest way to write and run two kinds of application: those an AI writes, and those that control equipment. Work
is worth doing if it helps one of them or takes a part away. Agreed on 23 December 2026, in this order:

1. `Task` on Axial, so that there is one runtime (16).
2. One `dotelm check`: types, rules, tests and missing rules in one answer, again whenever a file is saved (built, 12).
3. A base for control applications: inputs read at a fixed interval, the logic, then the outputs, which go to a safe state
   on any fault. Rules about the outputs are proved before a release (built: `builtin/control`).

4. `dotelm new`, `dotelm run`, `dotelm.json` and `scripts/install.sh` (built).
5. Two real applications, one of each kind (11).
6. Fewer parts. .NET is called through `dotelm bind`, and by hand only for what it cannot do; the C# helpers stay,
   because the generated code and our own libraries use them. Both proof engines stay: with many rules a full proof takes twice as long without
   the diagrams ([prover.md](prover.md#why-there-are-two-solvers)).

A rule may now depend on typed-in numbers: proofs take `String.toInt` and some other text functions as giving any value of
their type, and generated cases try texts that are numbers.

A trial application written with only what `dotelm new` gives (shared costs, 23 December 2026) left this open: `compare`
is not known to proofs.

Our own tools move to Elm (14) as a part of making the check fast (18): a pure function whose code and arguments did not
change needs no new test, and a proof can replace the tests of a rule, because it covers every input and is kept until the
code changes. For each piece, its tests are written as rules, and the tests of every rule that is proved are deleted.
Tests stay for what a proof takes for granted: the prover, the .NET code that the compiler writes, and effects. One
measured piece comes first.

**11: Serious applications, each in its own repository.** Which applications will exercise the compiler in real use?
They must run in real use, and what they show up must be fixed here.

**12: Every kind of verification in the command.** Elm's own tests run unchanged beside checks and conditions, with
fuzzing that shrinks and replays failures, snapshots changed only by an explicit command, and one report.
`dotelm test` runs unit and fuzz tests, `mutate` catches changes with them and a release build needs them to pass.
Snapshots change only through `dotelm approve`. Failing fuzz values are not saved, because runs use the same seed unless
asked otherwise. Still to do: `Test.Html`, which needs more packages, and proofs in the same report as tests.

**13: Speed.** Compiled programs at least as fast as C# written by hand; proofs that did not change are not run again.

**14: More of it in Elm.** A prebuilt first stage that lets the tool's own logic be written in Elm, and kernel functions
in Elm where the cost allows, so that proofs can see them. Then the formatter, in Elm.

**15: Packages** beyond the vendored ones.

**16: Foreign code.** Can a program use any .NET library and keep what Elm promises? The design is in
[foreign-code.md](foreign-code.md). In this order:

- *Scopes* (built). What a task opens is closed when the process that opened it ends, however it ends.
- *Bindings generated from a list of .NET methods* (built: `dotelm bind`), as an Elm module and its .NET code, both kept in the repository.
  Every call is a `Task` unless listed as pure; what it throws is an error value and what may be null is a `Maybe`.
- *Hiding* (built). A library cannot expose a generated module, nor a .NET type in anything it exposes. It offers a record of
  functions, which a test can replace.
- *Threads.* Waiting stays on the threads .NET shares, a call that blocks gets one of its own, and a long calculation in
  Elm can be given to a few set aside. Stopping a calculation needs the same checks as the limit on recursion.
- *Steps in order.* Whether they need syntax of their own is decided on a real sequence written with these.
- A running program gets a new version as [architecture.md](architecture.md#what-belongs-where) says: the old one is unloaded and the new one loaded.

**17: A limit on recursion** with a fault of its own. It never supports a proof.

**18: A full check under 5 minutes, an everyday one under 1.** Measured on 22 December 2026 (8 cores, 4 test threads):

| Stage | Time |
| --- | --- |
| format and readability | 15 s |
| build after a change, one project at a time | 70 s |
| tests: 851 s of work in parallel, 80 s alone | 320 s |
| corpus scores | 115 s |
| speed: Release build 32 s, measuring 77 s | 110 s |

The slowest tests are the chains of edits in BuildTests (two seeds, 60 s each), fifty fixed mutations (53 s), mutate
with tests (32 s) and very long expressions (29 s). Trimming them cannot halve the total. Running the scores beside
the tests can, but only once their answers do not depend on how busy the machine is: deadlines counted in work, with
z3's `rlimit` in place of its time limit. Speed has to be measured alone. An everyday check builds what changed and
runs the tests that depend on it. Without the 57 tests that take 2 s or more, the rest take about 43 s on four
threads; but a build after a change to the compiler takes 70 s by itself, so that has to shrink too.

Hosting, storage, grants, sign-in, clustering and screens are not part of this compiler. They are built on the
boundary by other projects.

## Every idea, and where it stands

On 24 December 2026. A line leaves this list when it is built and described in `docs/`, or refused.

**Next, in this order**

1. Data laid out flat, decided by the owner on 26 December 2026: the source stays pure and the compiler chooses how values
   lie in memory. By hand in C#, 200 records changed 5,000 times take 1.1 ms flat and 16 as linked objects, and trees as a
   compiler makes them 30 ms against 166; plain C takes 1.3 and 134. In order: an array in one block and wrappers without
   an object (built), lists of records, trees. If lists of records do not get within twice the time by hand, stop and tell
   the owner. Every step is compared with the program that has plain objects. The layout is the same for C, where a block
   counts its holders: with one it may be changed, with none it is given back at once, also inside a long step.
2. A serial port: first in Axial's network package, then in `Connection`, then `Modbus` over it. Tested with a pair of
   linked ports on one computer and with the serial chip of a small virtual machine.
3. Evaluation: how often is a program that an AI writes wrong, in dotelm, C#, F# and Blood? One control project that grows in ten
   steps against a pretend Modbus plant that fails in many ways, and an ordinary application with several users at once.
   What counts is unsafe moments, "done" while something is wrong, and old rules broken by a new change. The control project
   was done once each in dotelm, C# and F# on 24 December 2026. What it showed is fixed before the next, harder round.
4. The rest of the [grammar for messages](message-grammar.md): silence on a serial line, then text. `Modbus` uses it
   already, against a pretend device. A real device comes later.
5. A quick proof gets the same answer on a busy computer. A quick check with other builds beside it found 5 right answers in place
   of 31, though never a wrong one. Deadlines have to count work, not time (18).

**Later**

- *Correctness over time:* what was proved, tested and changed in each version, kept with the program and compared.
- *Stronger proofs:* `compare`, division by an unknown number, and values inside lists when a recording is repeated.
- *Mistakes agents make:* a table "write this, not that" in the instructions of a new project, from what the evaluation shows. A
  message or guide is changed only after comparing agents with the old and the new text.
- *Readings kept on disk* until they are sent. A `Jobs.Queue` is only in memory.
- *Changing the interval or the connection* of a control loop while it runs.
- *Scans that are never late.* .NET's memory clean-up and the operating system can delay a scan, and nobody has measured by
  how much. In order, each only if the one before is not enough: record how late the scans of a real control program are
  for a day on a busy computer; real-time Linux with a processor core for the loop; a separate small watchdog that makes
  the outputs safe when the loop goes quiet; native code for the scan alone, with one block of memory per scan and no
  clean-up, which a pure function allows. None of it replaces a safety PLC or an interlock where people can be hurt.
- *Stopping a long calculation* (17).
- *Finished control programs on Windows 10 IoT Enterprise and on Yocto Linux.* Native code (AOT) first, as
  [examples/terminal](../examples/terminal/README.md) is built; one folder with .NET in it where that fails. Started as a
  service, with safe outputs however it is stopped. Tested on both, not assumed. The tool may stay on Linux.
- *Unloading an app and loading its new version* while the other apps go on. The new version starts from `init`: no state is
  carried over, and no compiler is needed where it runs.
- *A download to install,* and the tool itself on systems other than Linux.

**Agreed in principle, and on hold until asked for**

- *The platform:* which version runs where, configuration and screens. It is another product.

**Not settled**

- Axial as a thin layer over a core written in Elm. Until then decisions stay in functions without effects, so that they can move.
- A language closer to F#, as a compiler of its own, after the Elm path is finished.

**Refused**

- Carrying the state of a running program over to a new version, with a function that changes its type (24 December 2026).
- Flow inside Elm, functions named `with...`, parser combinators for protocols, an environment service, and a forced
  scan style: a program may use one scan, several loops or jobs.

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
