# Plan

The aim is the simplest way to write and run two kinds of application: those an AI writes, and those that control
equipment. Work is worth doing if it helps one of them or takes a part away. .NET is the first target. The time to compile
and to get an answer matters most, then the speed of programs.

The open work is in [../backlog/](../backlog/) as tasks, ordered by priority, and the ideas not yet decided as drafts.
What works today is in [docs/](../docs/getting-started.md), and what tests hold the compiler to is in
[acceptance.md](acceptance.md).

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

## Another product: the platform

Not in this repository and not started. Ideas of 26 December 2026:

- Main is already checked, so builders only make the program for each machine and test it against real devices and services.
  The build that passed is the one that goes to production. Going back means loading the one before.
- Looking inside a program that runs: its state at any moment, which message led to a value, and an expression asked of a
  state. A new version can be given the messages that production received, to see where it differs before it goes there.
- State is looked at and never edited, because what was proved about it would no longer hold.
- Hard: secrets and personal data in what is recorded, what recording costs, and data changed in place, which must not change
  a state that somebody looks at.
