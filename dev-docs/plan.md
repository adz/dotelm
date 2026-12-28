# Plan

What is open, in order. What works today is in [docs/](../docs/getting-started.md), and what tests hold the compiler to is
in [acceptance.md](acceptance.md). A line leaves this page when it is built and described, or refused.

The aim is the simplest way to write and run two kinds of application: those an AI writes, and those that control
equipment. Work is worth doing if it helps one of them or takes a part away. .NET is the first target. The time to compile
and to get an answer matters most, then the speed of programs.

## Next, in this order

1. **Installing and upgrading:** one package without .NET, for .NET 10 and 11, which `scripts/package.sh` makes. Open: a
   place to download it from, a version that the tool can tell, and `dotelm upgrade`.
2. **Rules on ordinary records:** an `invariant` after a `type alias`. It holds where a signature says that name. A change
   that the compiler cannot prove is refused, with an example. The way out is a condition, or a version that checks and
   gives a `Result`. Nothing is checked silently while the program runs.
3. **Derive:** the compiler makes the reading and writing of JSON from the same type and its rules, later also of
   settings, database rows and messages. A `Schema` written by hand stays for what lives long. Settings for `main`
   then stop being a special case.
4. **Fast answers about a change to this repository.** Each test's record says what it really used, and a test whose
   program is the same as before does not run. Those most likely to fail go first. Tests that depend on time, the network
   or other programs always run, and a daily full run finds what was left out wrongly. The aim is two minutes.
5. **Effects in Elm, one language and one kind of file.** `Task` in a type marks a function with effects. `do` and `needs`
   are built. Then, each only when the owner has seen its design: `foreign` for a single function from .NET or C, whose
   type the compiler compares with .NET's own; whether every exposed function lists its effects; and changing data in
   place as an effect. No exceptions and no null. The .NET side of the web server is the first thing written in it, and
   the tool itself, the remaining F#, the last.
6. **Holes, second step:** also what the rules ask of the missing value, and which functions give the right type.
7. **Work shared by fingerprint,** over all cores and then over several computers. Each step has a version of its own in
   the fingerprint, so that a change to one keeps the results of the others.
8. **Data laid out flat,** written once, in the compiler in Elm. The source stays pure and the compiler chooses how
   values lie in memory. An array in one block and wrappers without an object are built; lists of records are next,
   then trees. If lists of records do not get within twice the time by hand, stop and tell the owner.
9. **A database and saved events** as libraries, with one small application that needs them, the web server and pages.
10. **A serial port** in `Connection`, on Axial's network package, then `Modbus` over it. Tested with a pair of linked
    ports on one computer and with the serial chip of a small virtual machine.
11. **The rest of the [grammar for messages](message-grammar.md):** silence on a serial line, then text.
12. **Two real applications,** one of each kind, each in its own repository. What they show up is fixed here.
13. **A harder evaluation:** one control project that grows in ten steps against a pretend Modbus plant that fails in
    many ways, and an ordinary application with several users at once, in dotelm, C#, F#, Python and Blood. What counts
    is unsafe moments, "done" while something is wrong, and old rules broken by a new change.
14. **Results in the right place from the start** in native programs, in place of a copy out of a work area. Copying
    takes 8% of the compiler's time, which is the most that this can save there.

## Proposed, order not decided

**Main moves only from one checked state to the next.** Several agents change one program at once, and a clean merge of
text can still be a wrong program.

- *Results by fingerprint.* A function's proofs, test results and compiled code are kept under a fingerprint of the function
  and all it depends on, and of the compiler. Another agent, copy or build server uses them again. The fingerprint has to
  cover everything that can change the answer; what touches the world outside is never kept.
- *A gate.* A change is compared by function, not by line, and combined with what main has become. Only what the
  combination affects is checked. It becomes main or is refused at once, with the reason. Removing or weakening a rule
  needs a person.
- *News that matters.* Main is a list of accepted changes: what changed, why and what was proved. The tool knows what an agent
  has read, used and changed, so it tells only of changes that reach those, as their effect on that work, several
  changes taken together. An agent hears before it starts that another is changing the same function.

**Open:** source stays in text files and Git for now. Does anything above need more?

## Later

- *Correctness over time:* what was proved, tested and changed in each version, kept with the program and compared.
- *Proofs that do not depend on how busy the computer is.* A quick check with other builds beside it found 5 right
  answers in place of 31, though never a wrong one. Deadlines have to count work, not time.
- *Memory of native programs that run long:* counting who holds each value works in a trial copy, uses far less memory,
  and was up to twice as slow in the compiler. Perhaps only for programs that run long.
- *Stronger proofs:* `compare`, division by an unknown number, and values inside lists when a recording is repeated.
- *A limit on recursion* with a fault of its own, and stopping a long calculation. Neither ever supports a proof.
- *Tests:* `Test.Html`, which needs more packages, and proofs in the same report as tests. Where a rule is proved, its tests can
  go; tests stay for what a proof takes for granted: the prover, the code that the compiler writes, and effects.
- *A full check of this repository under 5 minutes, and an everyday one under 1.*
- *Mistakes agents make:* a table "write this, not that" in the instructions of a new project, from what the evaluation
  shows. A message or guide is changed only after comparing agents with the old and the new text.
- *Packages* beyond the vendored ones.
- *Readings kept on disk* until they are sent. A `Jobs.Queue` is only in memory.
- *Changing the interval or the connection* of a control loop while it runs.
- *Scans that are never late.* .NET's memory clean-up and the operating system can delay a scan, and nobody has measured by
  how much. In order, each only if the one before is not enough: record how late the scans of a real control program are
  for a day on a busy computer; real-time Linux with a processor core for the loop; a separate small watchdog that makes
  the outputs safe when the loop goes quiet; native code for the scan alone, with one block of memory per scan and no
  clean-up, which a pure function allows. None of it replaces a safety PLC or an interlock where people can be hurt.
- *Finished control programs on Windows 10 IoT Enterprise and on Yocto Linux.* Native code first; one folder with .NET in it
  where that fails. Started as a service, with safe outputs however it is stopped. Tested on both, not assumed.
- *Unloading an app and loading its new version* while the other apps go on. The new version starts from `init`: no state is
  carried over, and no compiler is needed where it runs.
- *The tool itself* on systems other than Linux.

## Another product: the platform

Not in this repository and not started. Ideas of 26 December 2026:

- Main is already checked, so builders only make the program for each machine and test it against real devices and services.
  The build that passed is the one that goes to production. Going back means loading the one before.
- Looking inside a program that runs: its state at any moment, which message led to a value, and an expression asked of a
  state. A new version can be given the messages that production received, to see where it differs before it goes there.
- State is looked at and never edited, because what was proved about it would no longer hold.
- Hard: secrets and personal data in what is recorded, what recording costs, and data changed in place, which must not change
  a state that somebody looks at.

## Not settled

- Axial as a thin layer over a core written in Elm. Until then decisions stay in functions without effects, so that they can move.
- A syntax closer to F#, on this compiler, after the Elm path is finished.

## Refused

- Files of a kind of their own for code with effects.
- Compiling a native program in parts, and a data store that keeps answers up to date.
- Carrying the state of a running program over to a new version, with a function that changes its type.
- Flow inside Elm, functions named `with...`, parser combinators for protocols, an environment service, and a forced
  scan style: a program may use one scan, several loops or jobs.
