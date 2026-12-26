# Plan

What is open, in order. What works today is in [docs/](../docs/getting-started.md), and what tests hold the compiler to is
in [acceptance.md](acceptance.md). A line leaves this page when it is built and described, or refused.

The aim is the simplest way to write and run two kinds of application: those an AI writes, and those that control
equipment. Work is worth doing if it helps one of them or takes a part away. .NET is the first target. The time to compile
and to get an answer matters most, then the speed of programs.

## Next, in this order

1. **Checks, tests and proofs in the compiler in Elm,** proofs last. `check --fresh` is there: 100,000 lines take 0.7 s in
   place of 3.3. The first `check`, `build` and `run` get their errors there too. After an edit the F# compiler that stays
   is still a little faster at telling a mistake: 0.15 s against 0.19 for a small project, and 0.31 against 0.45 for
   100,000 lines. The compiler in Elm itself needs 0.02 and 0.29 s of that, all libraries read again, and the rest is the
   .NET tool around it. Preparing the machine code of all its assemblies together, or another garbage collector, does not
   make that start faster. A small native program in front of the compiler might. The first `check` with rules or tests
   needs nothing of the F# compiler. Next are the check after an edit, the search for missing rules, and the editor.
   F# code that will be replaced is not tidied.
2. **Evaluation of how code with effects is written,** before any of it is built. Such code is marked and kept in files
   of its own, with no exceptions and no null, and changing data counts as an effect. Compared: `Task` as it is, lines
   that say what a function needs and how it fails, and forms that models know from other languages, each with and
   without a short introduction. What counts is right the first time, tries, time, planted mistakes found and ways round
   the marks.
3. **Derive:** the compiler makes the reading and writing of a type, for settings, JSON, database rows and messages. A
   `Schema` written by hand stays for what lives long. Settings for `main` then stop being a special case. Designed
   first.
4. **Work shared by fingerprint,** over all cores and then over several computers. Each step has a version of its own in
   the fingerprint, so that a change to one keeps the results of the others. The first trial shares proofs between two
   copies.
5. **A trial of a data store that keeps its answers up to date:** tables, and pure functions over them that only pass on
   changes. Events on disk say what was decided, and the tables can be made again from them. With 100,000 orders, and
   with a million entities, each with its events in order and its faults to itself.
6. **Results in the right place from the start** in native programs, in place of a copy out of a work area. Copying
   takes 8% of the compiler's time, which is the most that this can save there.
7. **The formatter in Elm.** elm-format does not know the additions of this language.
8. **A web server, a database, events and pages** as libraries, with one small application that needs them all.
9. **Data laid out flat,** written once, in the compiler in Elm. The source stays pure and the compiler chooses how
    values lie in memory. An array in one block and wrappers without an object are built; lists of records are next,
    then trees. If lists of records do not get within twice the time by hand, stop and tell the owner.
10. **A serial port** in `Connection`, on Axial's network package, then `Modbus` over it. Tested with a pair of linked
    ports on one computer and with the serial chip of a small virtual machine.
11. **A harder evaluation:** one control project that grows in ten steps against a pretend Modbus plant that fails in
    many ways, and an ordinary application with several users at once, in dotelm, C#, F#, Python and Blood. What counts
    is unsafe moments, "done" while something is wrong, and old rules broken by a new change.
12. **The rest of the [grammar for messages](message-grammar.md):** silence on a serial line, then text.
13. **Proofs that do not depend on how busy the computer is.** A quick check with other builds beside it found 5 right
    answers in place of 31, though never a wrong one. Deadlines have to count work, not time.
14. **Two real applications,** one of each kind, each in its own repository. What they show up is fixed here.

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
- *Finished programs in parts.* The C of a native program is one file, which takes the C compiler 17 s for the compiler
  written in Elm. Parts kept by fingerprint would compile only what changed, and on several cores. The optimiser copies code
  between functions, so what this gains has to be measured. A release may still be compiled as a whole.

**Open:** source stays in text files and Git for now. Does anything above need more?

## Later

- *Correctness over time:* what was proved, tested and changed in each version, kept with the program and compared.
- *Stronger proofs:* `compare`, division by an unknown number, and values inside lists when a recording is repeated.
- *A limit on recursion* with a fault of its own, and stopping a long calculation. Neither ever supports a proof.
- *Steps in order* without nesting `andThen`, decided on a real sequence ([foreign-code.md](foreign-code.md#steps-in-order)).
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
- *A download to install,* and the tool itself on systems other than Linux.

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

- Carrying the state of a running program over to a new version, with a function that changes its type.
- Flow inside Elm, functions named `with...`, parser combinators for protocols, an environment service, and a forced
  scan style: a program may use one scan, several loops or jobs.
