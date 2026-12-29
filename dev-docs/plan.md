# Plan

What is open, in order. What works today is in [docs/](../docs/getting-started.md), and what tests hold the compiler to is
in [acceptance.md](acceptance.md). A line leaves this page when it is built and described, or refused.

The aim is the simplest way to write and run two kinds of application: those an AI writes, and those that control
equipment. Work is worth doing if it helps one of them or takes a part away. .NET is the first target. The time to compile
and to get an answer matters most, then the speed of programs.

## Next, in this order

1. **dotelm on the computers that people have,** installed, used and upgraded in the same way on each:
   - *Proving on Debian 12 on arm64.* The z3 for it needs a C library of 2.38. **Open:** is anybody there who proves?
   - *Windows 7.* dotelm itself cannot run there, as .NET 10 does not. What it makes has to: a library for a program on
     .NET 8, on x64 and x86. Microsoft supports no .NET on it, so this is tried and not promised.
   - *A checker that stays, on Windows,* as on Linux. Without it each check there begins anew.
   - *Later, Macs with an Apple chip.* Either dotelm runs on macOS itself, which needs its C there and a package for
     `osx-arm64`, or in Windows for ARM on such a Mac, which runs the programs for x64 but has not been tried. Until
     then, names of systems and the layout of packages leave room for both.
   - *One folder for each system, in several wrappings.* `scripts/package.sh` and `scripts/package-windows.sh` make the
     folder, once. The archive, the NuGet packages and those of operating systems hold that same folder and add nothing
     to it, so they cannot differ in what they do. Each wrapping leaves upgrading to whoever installed it.
   - *NuGet packages,* with a version that a project pins: `dotelm` as a .NET tool for who writes Elm
     (`scripts/nuget.sh`), and `DotElm.Build` for who only builds a C# or F# solution with Elm in it. They are made and
     installed on the same computer for now. **Open:** where they are published later.
   - *NixOS:* a flake in this repository, so that `nix run`, `nix profile`, a system's configuration and devenv all take
     the same `dotelm`, made from its source. The program of a release does not start there, as it looks for the C
     library where NixOS has none.
   - *Gentoo, not begun until the owner says so:* an ebuild that makes it from source, with the C compiler and the settings of that system, and a `-bin` one
     that takes a release. **Open:** the overlay needs a repository of its own.
   - *An installer for Windows, not begun until the owner says so:* an MSI for one user without an administrator, signed.
     Then `.deb` and `.rpm`.
   - *One command, the version of the project:* an installed `dotelm` runs the version that `dotnet-tools.json` names,
     straight from where NuGet keeps it.
   Each of these systems is tried before a release, as Ubuntu, Debian and Windows are.
2. **A first release to download,** so that `dotelm upgrade` finds one. The packages, the version and the upgrade are
   built and tested, and a tag publishes them ([acceptance.md](acceptance.md#a-release)). The owner decides when.
3. **Records with names in C#:** `new Inputs { now = 5 }` for a type alias that a module exposes, and names for the
   parameters of every record's constructor.
4. **The Elm of others:** the programs of [Elm Exactly](https://github.com/eco-lang/elm-test-suite), a test suite for Elm
   compilers beside a formal definition of the language. It departs from Elm 0.19 in places, so each difference is judged.
5. **Derive:** the compiler makes the reading and writing of JSON from the same type and its rules, later also of
   settings, database rows and messages. A `Schema` written by hand stays for what lives long. Settings for `main`
   then stop being a special case. With it, a place where a rule on a record cannot be asked, such as
   `Decoder Account`, is listed as not proved.
6. **Fast answers about a change to this repository.** Each test's record says what it really used, and a test whose
   program is the same as before does not run. Those most likely to fail go first. Tests that depend on time, the network
   or other programs always run, and a daily full run finds what was left out wrongly. The aim is two minutes.
7. **Effects in Elm, one language and one kind of file.** `Task` in a type marks a function with effects. `do` and `needs`
   are built. Then, each only when the owner has seen its design: `foreign` for a single function from .NET or C, whose
   type the compiler compares with .NET's own; whether every exposed function lists its effects; and changing data in
   place as an effect. No exceptions and no null. The .NET side of the web server is the first thing written in it, and
   the tool itself, the remaining F#, the last.
8. **Work shared by fingerprint,** over all cores and then over several computers. Each step has a version of its own in
   the fingerprint, so that a change to one keeps the results of the others.
9. **Data laid out flat,** written once, in the compiler in Elm. The source stays pure and the compiler chooses how
   values lie in memory. An array in one block and wrappers without an object are built; lists of records are next,
   then trees. If lists of records do not get within twice the time by hand, stop and tell the owner.
10. **A database and saved events** as libraries, with one small application that needs them, the web server and pages.
11. **A serial port** in `Connection`, on Axial's network package, then `Modbus` over it. Tested with a pair of linked
    ports on one computer and with the serial chip of a small virtual machine.
12. **The rest of the [grammar for messages](message-grammar.md):** silence on a serial line, then the rest of text.
13. **Two real applications,** one of each kind, each in its own repository. What they show up is fixed here.
14. **A harder evaluation:** one control project that grows in ten steps against a pretend Modbus plant that fails in
    many ways, and an ordinary application with several users at once, in dotelm, C#, F#, Python and Blood. What counts
    is unsafe moments, "done" while something is wrong, and old rules broken by a new change.
15. **Results in the right place from the start** in native programs, in place of a copy out of a work area. Copying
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

**Rules that notice more.** From [WireLab](https://github.com/davidfowl/wirelab), which breaks its own HTTP servers on purpose:

- *Mistakes with a name.* Beside a rule stands a wrong version of the code, such as "the halt was not answered", and a
  check fails when no rule or test catches it. `dotelm mutate` finds gaps by small changes at random; these stay.
- *This happens at least once.* A rule about a case that never occurs passes without saying anything.
- *Every wait answers five questions:* who owns it, what it holds meanwhile, what can end it, by when, and what follows if
  nothing does. As a library or a check, for control programs first.
- *Recordings from real equipment* are judged by the same rules as the logic.
- *Known failures of others,* such as published CVEs, become a rule, a test and a mistake with a name in the libraries that
  could have them.

**Open:** where does a mistake with a name stand, without new syntax?

**Proven parts for what touches the world.** Logic is written in Elm, where the prover sees it and .NET and C both get it:
formats of messages, framing, the states of a connection, limits and trying again. What is left for each target is a small
layer of sockets, files, the clock and cryptography, from the best proven code there is:

| Part | Candidate | Licence |
| --- | --- | --- |
| Cryptography | [HACL*](https://github.com/hacl-star/hacl-star). Not translated to Elm, which cannot promise that the time taken tells nothing of a secret | Apache 2.0 |
| Reading binary messages in C | [EverParse](https://github.com/project-everest/everparse), if our own from Elm is not enough | Apache 2.0 |
| HTTP/1.1 | A reader and a writer in Elm, from RFC 9112. First for C, which has none; Kestrel stays the usual one on .NET until ours has earned its place | |
| A server in C, to compare with | WireLab's, of about 2,700 lines | None, so nothing of it is copied or shipped |

The reader takes bytes as they come and gives a request, a refusal, or that it needs more. Its rules: no bytes make it
fail, two lengths that disagree are refused, it holds no more than its limit, and the answer does not depend on how the
bytes were cut. No proven TLS is known that could be taken as it is.

**Open:** a program in C carries out effects on one thread. How does a server there answer many at once?

**A second opinion on proofs.** `dotelm` writes a function and its rules for [Lean](https://lean-lang.org), which checks the proof
without our prover or z3. The formal definition of Elm Exactly shows how Elm looks there.

## Later

- **A shared library through C,** `dotelm build --target c --as lib`: a `.so` or `.dll` with a header, which any program
  that can call C loads, without .NET. That lets Elm extend a platform that exists already. It needs a stable way to
  give and take values, memory that the caller can hand back, and a fault that does not end the caller's program.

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
- *A compact layout* for `dotelm format`, which a project can choose in place of that of elm-format. It is
  [agreed](formatting.md).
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

- Installing by a script that is fetched from the internet and run.
- Files of a kind of their own for code with effects.
- Compiling a native program in parts, and a data store that keeps answers up to date.
- Carrying the state of a running program over to a new version, with a function that changes its type.
- Flow inside Elm, functions named `with...`, parser combinators for protocols, an environment service, and a forced
  scan style: a program may use one scan, several loops or jobs.
