# Native programs: where we are on 24 December 2026

The tag `before-native` marks this point. Everything up to it makes .NET programs. This page says what the first trial of
native programs showed, what was decided, and what comes next.

## What works at the tag

One application of about 100,000 lines, 5,300 rules and 5,200 tests, on a laptop with 4 cores:

| | Time |
| --- | --- |
| Everything proved and tested, from nothing | 71 to 75 s |
| One function changed, one command | 11 s |
| One function changed, `dotelm check --watch` | 2.5 to 2.9 s |
| Nothing changed | 8 s |

All 1,071 tests ran on commit `a62a345`. Two failed because a rule that had been undecided was now decided, and rightly.
Their expected answers were changed in `7af29b6`, where the 336 nearest tests pass. The full set was not run again there.

## The trial

The tag `trial-native-lexer` holds the trial, in `trials/native`. It is an experiment, not written to this repository's
rules, so it is not on `main`. It turns the compiler's flat form (`Flat.fs`) into C, and was tried on a lexer for Elm, written in Elm:

| The 100,000 lines | F# on .NET | Elm on .NET | Elm native |
| --- | --- | --- | --- |
| Time | 46 to 49 ms | 54 to 58 ms | 16 ms |
| The same, keeping every result | | | 23 ms |
| Memory of the process | 64 MB | 66 MB | 11 MB |

The native lexer gives the same bytes as the F# one on 1,232,275 texts: Elm files, every Unicode character, and texts
broken on purpose. Valgrind found no mistakes on 3,291 of them; it can't see every mistake inside a block of memory.

- **Memory** is taken in a row. After a step, what the program keeps is copied and the rest is given back at once. The
  longest copy took 0.33 ms. This is sound because an Elm value never changes and never refers to a newer one.
- **The C compiler is the slow part**: 2.0 s for this program with `-O2`, 0.24 s with `-O0`.
- **Not tried**: effects, threads, a long calculation that fills the memory before its step ends, deep recursion that is
  no loop, and most of the library. About 30 basic operations are written.

To run it, check out that tag, build the command line tool and then, in `trials/native`:

```bash
dotnet build -c Release && dotnet bin/Release/net10.0/DotElm.Tests.dll lexing.h
gcc -O2 -w -o race race.c -lm
```

`race race FILE ROUNDS` times it and `race show FILE` writes its answers. `FILE` holds texts, each as its length in 8
bytes and then its UTF-16 units.

## Decided

- Native is a second output, through C. .NET stays, and answers `dotelm check`.
- The layer under a native program is C too, and small. Proving it with F* is for later.
- Code that has effects is always marked. Elm code is never impure.
- Three parts, each with its own certainty:

| Part | Written in | Certainty |
| --- | --- | --- |
| Decisions: retry, time limits, order, stopping, cleaning up | Elm | proved |
| Open, read, write, close, wait | a little C | tested with faults made on purpose |
| Encryption, HTTP, databases, queues | Axial on .NET, compiled to a library | tested |

The second and third parts only carry out requests and report what happened. A control loop uses the first two alone.

## The compiler in Elm

`src/DotElm.InElm` holds the parts of the compiler that are written in Elm. The tool does not use them yet. Tests keep each
part equal to the F# one, so a change to one needs the same change to the other.

| Part | In Elm | Kept equal by |
| --- | --- | --- |
| Lexer and parser | `Lexing`, `Reading`, `Parsing` | `ElmParserTests`: every Elm file here, and broken texts |
| Order of dependencies | `Graph` | `ElmGraphTests`: random graphs and long chains |
| Written types and type declarations | `ResolveTypes`, `TypeText`, `Reports` | `ElmTypesTests`: every Elm file here, and declarations made at random |
| Imports, names, operators, what is exposed | `Imports`, `Scope`, `Lookup`, `Definitions`, `Exports`, `Resolve` | `ElmCheckingTests`: every Elm file here, and texts with random mistakes, permissions and failed imports |
| Types, missing cases, what importers see | `Solve`, `Infer`, `Coverage`, `Interfaces`, `Checking` | the same tests, which compare all that is found out about a module |
| Libraries, which modules to check, in what order and surroundings | `Json`, `Catalog`, `Project` | `ElmProjectTests`: the libraries, and random projects with circles, wrong names and missing modules |
| From checked modules to a plain core without syntax | `Core`, `Lower`, `Meanings` | `ElmCheckingTests`: the same core, down to the numbering |
| List functions in a row as one loop | `Joining` | `ElmFlatTests`, as the next one |
| Shorter expressions, small functions written out | `Shortcuts`, `Inlining` | `ElmFlatTests`: a program with rare uses, and this compiler itself |
| Plain methods for what a program reaches | `Flat`, `Linking`, `Flattening` | `ElmFlatTests`: the same methods, also for all libraries |
| Work that nobody needs is left out | `Needed` | `ElmFlatTests`, from a third of the definitions |
| Records that are changed in place, for C only | `InPlace` | `ElmNativeTests`: samples that read the old one after |
| From plain methods to C, and all steps together | `Native`, `NativeCode`, `NativeLibrary`, `NativeText`, `Compiler` | `ElmNativeTests`: a program with many small uses says the same on .NET, and this compiler makes the same compiler |

Reading 100,000 lines into trees, on the same laptop:

| | Time |
| --- | --- |
| F# parser | 125 ms |
| Elm parser on .NET | 153 ms |
| Elm parser on .NET, its trees turned into the F# ones | 188 ms |
| Elm parser through C, `-O2` | 62 ms |

From the same text to everything that a check finds, without the proofs, on one core:

| | Time | Memory made |
| --- | --- | --- |
| F# | 765 ms | 978 MB |
| Elm on .NET | 1,068 ms | 1,776 MB |
| Elm through C, `-O2`, a new process that reads and checks the libraries too | 544 ms | 92 MB kept |

On 26 December 2026 the two on .NET were timed again, with the collector that the tool uses: F# 979 ms, Elm 1,616 ms. Elm
makes twice as much memory, and collecting it takes 360 ms of that against 107. Its objects are of many kinds: list cells
and pairs are 12% each. Changing values in place makes 13% less and is not faster here.

The C program was tried outside this repository. Its interfaces are the same, byte for byte, as those of F#. Each module
is parsed and checked in a work area of at most 11 MB. Only the result is copied out, and the next module uses the area
again. Without that the same program takes 1,020 ms and 1,361 MB: most of the time went to memory that nothing needs.

Modules that do not import one another can be checked at once, which neither number uses.

The tool changes over when the parts in Elm give the same answers and are about as fast. On .NET they are slower, so they
change over as a native program. The last compiler that works builds the next one.

### The compiler builds itself

`Compiler.compiled` goes from the texts of the libraries and of a project to one program in C. What every such program
needs and Elm can't say is in `native/runtime.h`: memory, whole numbers, texts, function values and lists. `compiler.c` reads
the files and writes the answer.

`ElmNativeTests` makes the compiler in C on .NET, builds that with `gcc`, and has it compile the same files. Both write the
same C, byte for byte. On the same laptop, for the libraries and the 24,000 lines of the compiler:

| | Time | Memory of the process |
| --- | --- | --- |
| The native compiler, `-O2`, one core | 1.25 s | 1,640 MB |
| The same, with work areas for reading and checking a module | 1.04 s | 920 MB |
| `gcc -O2` for the 126,000 lines of C it writes | 17 s | 400 MB |
| `gcc -O0` for the same | 5 s | 340 MB |

It has no proofs, and not all of elm/core: a program that needs more gets a message that names it.

### Records changed in place

`{ model | count = 1 }` makes a new record. When nobody can see the old one again, the C writes into that one instead.
`InPlace` finds out where. A value is new when it was just made, and stays so until something keeps it: a list, another
record, a function value, or a call that is not known to let go of it. Reading a field keeps nothing. A function that is
given a new value gets a second version, which may change it. No program can tell, except by its speed: 1,000,000
updates of a record with 12 fields take 2.9 ms, where they took 13 ms.

A record that something else still holds is copied, as before.

The same holds for trees: custom types that have themselves in them, such as `Dict`, `Set` and your own. When a node is
matched on and nothing needs it any more, the next node of the same constructor gets its place. A function that makes such
a node gets a version that is given one. A tree is new only when all its nodes are; keys and values may be old, as they are
never written to. A function that only reads a tree, such as `Dict.get`, leaves it new. Sampled.elm has trees that
something still holds, and each safety rule was removed once to see that those samples notice.

| Program | Before | Now |
| --- | ---: | ---: |
| `Dict` of 100,000 numbers | 65 ms, 131 MB | 40 ms, 45 MB |
| `Set` of 50,000 | 50 ms, 225 MB | 43 ms, 69 MB |
| AVL tree of 100,000 | 24 ms, 86 MB | 19 ms, 5 MB |

It costs the compiler 4% of its time. Lists and `Array` are not changed in place yet, nor is what `Dict.foldl` hands on,
which `Set.union` and `Dict.filter` are made of.
Methods in work areas are never given a new value, because an older record must not point into an area.

The .NET output does this for records only, through `InPlace.fs`. It may choose other records than C does. Both have to give
the answers that `ElmNativeTests` has for the samples, which were written down before anything was changed in place.

A list, a tuple or a constructor whose parts are all written in the code, as `Add 5`, is there when the program starts.
It is a row of words in the C, so nothing is made while the program runs. Not when a `Float` is in it, or a record.

### Programs with effects

`Terminal`, `FileSystem` and `Connection`, which is TCP, work in C. A program is `Compiler.compiled` and `native/program.c` after it.
`Native.fs` does that for `dotelm build --target native`, and keeps the compiler as a program in `libraries/native/made`
beside the tool.

A task is a small record of what it is: a result, an error, a function for what comes after another task, or something to
ask of the computer. `carry_out` in `native/tasks.h` is a loop that does the first task and gives its result to the next
function. Only what is asked of the computer has effects, in `files.h`, `terminal.h` and `connection.h`, and that
code decides nothing. All of it is on one thread. Waiting for a time and stopping are not there yet.

`builtin/connection` shows how to add effects: a hidden `foreign module` with a few operations, each written in C and on
.NET, and ordinary Elm on top. Every operation that can wait has a time limit. In C it connects to addresses only, since
looking up a name can take longer than any limit.

Between two steps a program needs its task and what waits for the result, and nothing else. When memory has twice what was
needed the last time, those are copied to a second area and the first one is free. Types are not known while a program
runs. So a function value comes with what copies each thing it holds, and a result with what copies it. A value that is used
in several places is copied once. A long calculation gives nothing back until its step ends.

An order desk of 1,500 lines, written by an AI for another comparison and not in this repository, on the same laptop:

| | C | C# on .NET, another program for the same job |
| --- | --- | --- |
| 7 lines of input | under 0.01 s, 2 MB | 0.09 s, 29 MB |
| 100,000 lines of input | 7.5 s, 258 MB | 17.8 s, 3.9 GB |

Both keep what they need to undo any command. The programs differ, so this says little about the languages. The program in
C also gave the right answers when it was killed at random while it wrote.

`PrimitiveTests` has answers that are written down for elm/core's functions, and `ElmNativeTests` asks for all of them in
C too. `letters.h` has the capital and small letters of .NET; `NativeLetters.fs` writes it.

`ElmNativeTests` runs one program with every task on .NET and in C, with the same input, and compares what it writes, its
exit code and its files. The one in C gives memory back at every step there and overwrites what it leaves. A second program
talks to a device that hangs, stops halfway, sends rubbish and breaks the connection.

### Calls of known functions

A function given to `List.map` was called through a general step that works for any function. When the compiler sees which
function it is, it now writes the method once more for that function, and calls it by name. The C compiler then makes one
loop of both. This also goes for your own functions that take a function, unless a loop gives them another one halfway.
`KnownCalls` finds where it pays.

The programs of the speed test on 25 December 2026, in milliseconds, `gcc -O2`, on the same laptop as in
[running-speed.md](../docs/running-speed.md):

| | C before | C now | Elm on .NET | C# that changes in place |
| --- | ---: | ---: | ---: | ---: |
| Own list | 26 | 14 | 329 | 3.8 |
| Core `List` | 21 | 7.0 | 165 | 3.8 |
| List of records | 16 | 4.8 | 30 | 3.0 |
| `Dict` | 81 | 71 | 226 | 5.6 |
| `Set` | 53 | 47 | 202 | 7.1 |
| `Array` | 25 | 24 | 104 | 1.0 |
| Record update | 11.5 | 12.3 | 24 | 3.0 |

The times in C leave out giving memory back, since each round starts with an empty area. The compiler itself went from 1.20
to 1.04 seconds for its own source, with 3% more C.

Items next to each other in blocks of 32 were tried by hand in C, and took longer than pairs: 7.5 ms against 6.9 for the core
list. That version still had faults, so it is no final answer.

### When the compiler finds that it is wrong

A step may rely on what an earlier one has shown, such as that some branch of a `case` applies. Where that turns out to be
false, the step leaves a mark that says what is wrong, and gives those marks instead of a program. It never continues with
a made-up value.

### To clean up after the change

The parts in Elm follow the F# ones step by step, down to how things are numbered, because that is how they are compared.
Once the compiler builds itself they can have a shape of their own:

- State that is handed from step to step by name in `Lower`.
- Functions with six or seven parameters.
- `Parsing`, `Infer` and `Definitions`, which have more than 1,700 lines each.

## Next

1. A control loop that runs natively every 10 ms, and how late its scans are, beside the same loop on .NET.
2. One HTTP request through Axial as a compiled library.
3. Axial's decisions in Elm, first time limits and retries.

## To find out by trying

Small trials, of which only what measurably helps is kept. They are judged by the time to an answer, by how much is
proved, and by how well AIs do with them in the evals.

- Machine code made for each function by dotelm itself and kept by fingerprint, against going through C.
- One shape for every program: its state, inputs, rules and outputs, and nothing else.
- Rules first: the tool searches for the code of a small function.
- Proofs that carry a short reason which is quick to check again.
- Pure steps in place of effects: events in, a new state and requests out, and one fixed loop that carries them out.
- No code generators: the compiler works out in advance what is already known, such as a message format.
