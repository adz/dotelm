# 3. Backend trial: IL or C#

**Read:** `AGENTS.md`, `docs/architecture.md` (Stages), `docs/language.md` (Meaning, Integer overflow).

This was an experiment to choose a design; its code has been removed. **Result:** direct IL through `PersistedAssemblyBuilder`
reloaded 23.6 times faster for a small module and 22.0 times for a large one; running speed was the same within noise.
The handwritten C# reference programs it used remain in `tests/Termacy.Elm.Speed/Reference`.

**Build**

- A small typed core, enough for the programs below: functions, partial application, closures, `let`, `case` on custom types with
  data, records and record update, generic functions and types, checked `Int` arithmetic, self tail calls as loops.
- Two generators that read the same core: IL through `PersistedAssemblyBuilder`, and C# compiled by Roslyn. Make each as good as you
  reasonably can. Do not write one carelessly to favour the other.
- These programs, built as core by hand:
  1. A generic list with `map`, `filter` and `foldl`, over 1,000,000 items, with closures that capture values.
  2. A generic balanced tree dictionary: 100,000 inserts and lookups.
  3. An `update` function: a message type with about 15 cases, a record of about 12 fields, 1,000,000 messages.
  4. Tight `Int` arithmetic with a tail call.
- A generated module of about 1,000 lines of Elm in the same mix of shapes, and one of about 10,000, to time compiling.

**Measure**, with release builds, both generators in one process, alternating, after warming up, median and range of at least 20 runs:

| | |
| --- | --- |
| Reload | From core to the first call returning, for each module size. Also the very first time in a new process |
| Speed | Each program, once .NET has optimised it. Also the first call straight after loading |
| Memory | Allocated for each program |
| Unloading | 200 reloads of one module, with old versions collected |

Plain handwritten C# for programs 1, 3 and 4 is the reference for speed.

**Done when**

- Both generators give the same, correct answers for every program, including a crash on overflow.
- Every IL assembly passes ILVerify, or the reason it cannot is shown to be harmless.
- One command repeats the measurements.
- A results page gives the machine, the numbers, what was awkward in each generator, its size in lines, and a
  recommendation. Say plainly where the two are equal or the result is noisy.
