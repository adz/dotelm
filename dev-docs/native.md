# Native programs

`dotelm build --target native` makes a program that needs no .NET, through C. What works in one is in
[targets.md](../docs/targets.md). This page says how it is made.

- .NET stays, for programs in a .NET host, for proofs and for `dotelm check`.
- What lies under a native program is C too, and small. Code that has effects is always marked; Elm code is never impure.
- There are three parts, each with its own certainty. The last two only carry out requests and report what happened. A
  control loop uses the first two alone.

| Part | Written in | Certainty |
| --- | --- | --- |
| Decisions: retry, time limits, order, stopping, cleaning up | Elm | proved |
| Open, read, write, close, wait | a little C | tested with faults made on purpose |
| Encryption, HTTP, databases, queues (not built) | Axial on .NET, compiled to a library | tested |

## The compiler in Elm

`src/DotElm.InElm` holds the parts of the compiler that are written in Elm. They make native programs, and the finished .NET
programs of `build` and `run`, and find the errors when there is no program. They also do `check --fresh`, and find the
errors for the first `check` of a project, before anything is proved or tested: `Told.elm` writes the errors and `Told.fs`
reads them. For that check they also make the program that runs the tests, and hand the project's core to the prover, which
is in F#: `CoreTold.elm` writes it and `CoreRead.fs` reads it. `CoreReadTests` compares it with the core of the F#
compiler, and what is proved of both.

The F# compiler still does the checks that remember between edits, those with recordings, and the search for missing rules. When a program has no errors
and still cannot be made, as when its `main` is missing, it says why. It also takes over when the one in Elm has not been
made yet (`dotelm prepare`), when `--libraries` names other libraries, and when something is wrong with a library of the
project. Tests keep each part equal to the F# one, so a change to one needs the same change to the other.

What .NET offers reaches the compiler in Elm as text, which `Provided.fs` writes and `Provided.elm` reads. For a method
that has the types of its parameters and of its result, which must be those that the Elm signature asks for.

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
| Speed-ups for finished programs | `Specialised`, `Unwrapped`, `Marks`, `Finishing` | `ElmInstructionTests` |
| From plain methods to .NET | `Instructions`, `Classes`, `Naming`, `Reached`, `Provided` | `AssembledTests` |
| From plain methods to C, and all steps together | `Native`, `NativeCode`, `NativeLibrary`, `NativeText`, `Compiler` | `ElmNativeTests`: a program with many small uses says the same on .NET, and this compiler makes the same compiler |

For .NET the compiler writes the program as text, and `src/DotElm.Assembler` makes the file of it. `AssembledTests` compares
whole programs with those of the F# compiler, down to each instruction.

A part takes over from the F# one when it gives the same answers and is at least as fast. From text to all that a check
finds, without proofs, for 100,000 lines on one core of an Intel i5-10310U:

| | 24 December 2026 | 26 December 2026, with the collector the tool uses |
| --- | --- | --- |
| F# | 765 ms | 979 ms |
| Elm on .NET | 1,068 ms | 1,616 ms |
| Elm through C, a new process that reads and checks the libraries too | 544 ms | not timed |

On .NET, Elm makes twice as much memory as F#, of many kinds of objects, and collecting it takes 360 ms against 107.
Through C, each module is parsed and checked in a work area of at most 11 MB. Only the result is copied out, and the next
module uses the area again. Without that it takes twice as long. Modules that do not import one another are checked at the
same time ([below](#several-cores)).

From text to the finished .NET file, as the installed `dotelm build` takes on the same laptop, on 26 December 2026:

| | F# | Elm through C |
| --- | --- | --- |
| 100,000 lines | 10.2 s, 0.7 GB | 3.0 s, 1.6 GB |
| `examples/modbus` | 0.82 s | 0.37 s |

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

A program that needs a part of elm/core that is missing gets a message that names it.

The C is one file, and compiling it is the slow part.

### When the compiler finds that it is wrong

A step may rely on what an earlier one has shown, such as that some branch of a `case` applies. Where that turns out to be
false, the step leaves a mark that says what is wrong, and gives those marks instead of a program. It never continues with
a made-up value.

### To clean up once the F# compiler is gone

The parts in Elm follow the F# ones step by step, down to how things are numbered, because that is how they are compared.
After that they can have a shape of their own:

- State that is handed from step to step by name in `Lower`.
- Functions with six or seven parameters.
- `Parsing`, `Infer` and `Definitions`, which have more than 1,700 lines each.

## Memory

Memory is taken in a row. After a step, what the program keeps is copied and the rest is given back at once. This is sound
because an Elm value never refers to a newer one. A long calculation gives nothing back until its step ends. What should
come in its place for data in blocks is in [plan.md](plan.md#next-in-this-order).

### Several cores

When the first items of a `List.map` have taken more than 128 KB of memory, the other items are given to all cores
(`native/spread.h`). An Elm function changes nothing that others can see, so no program can tell, and nothing has to be
marked in the code. Each item works in the work area of its thread. Its result is copied out, and the area is empty for
the next item. A map inside another one stays on the core that it is on.

What can be seen from outside keeps its order: an item that fails, or logs something, waits for all items before it. So the
first item that fails is the one that is told, on any number of cores.

This only helps where the work is in a `List.map`. A fold needs the result of the item before, and so does a loop that
`Joining` made of a map and a fold. The compiler does its modules and methods with maps for that reason. For 100,000 lines,
from the text to the finished .NET program as text, on a laptop with four cores:

| | Time | Memory |
| --- | --- | --- |
| Folds, without work areas for methods | 3.5 s | 3,000 MB |
| Maps, on one core | 2.9 s | 1,480 MB |
| Maps, on four cores | 1.8 s | 1,570 MB |

Programs that carry out tasks are not spread yet, because their memory moves between two steps.

### Records and trees changed in place

`{ model | count = 1 }` makes a new record. When nobody can see the old one again, the C writes into that one instead.
`InPlace` finds out where. A value is new when it was just made, and stays so until something keeps it: a list, another
record, a function value, or a call that is not known to let go of it. Reading a field keeps nothing. A function that is
given a new value gets a second version, which may change it. A record that something else still holds is copied. No
program can tell, except by its speed.

The same holds for trees: custom types that have themselves in them, such as `Dict`, `Set` and your own. When a node is
matched on and nothing needs it any more, the next node of the same constructor gets its place. A function that makes such
a node gets a version that is given one. A tree is new only when all its nodes are; keys and values may be old, as they are
never written to. A function that only reads a tree, such as `Dict.get`, leaves it new. Sampled.elm has trees that
something still holds, and each safety rule was removed once to see that those samples notice.

Lists and `Array` are not changed in place, nor is what `Dict.foldl` hands on, which `Set.union` and `Dict.filter` are made of.
Methods in work areas are never given a new value, because an older record must not point into an area.

The .NET output has another way, `Marks`, which finds out while the program runs ([core.md](core.md)). Both have to give the
answers that `ElmNativeTests` has for the samples, which were written down before anything was changed in place.

A list, a tuple or a constructor whose parts are all written in the code, as `Add 5`, is there when the program starts.
It is a row of words in the C, so nothing is made while the program runs. Not when a `Float` is in it, or a record.

## Programs with effects

`Terminal`, `FileSystem` and `Connection`, which is TCP, work in C. A program is `Compiler.compiled` and `native/program.c` after it.
`Native.fs` does that for `dotelm build --target native`, and keeps the compiler as a program in `libraries/native/made`
beside the tool.

A task is a small record of what it is: a result, an error, a function for what comes after another task, or something to
ask of the computer. `carry_out` in `native/tasks.h` is a loop that does the first task and gives its result to the next
function. Only what is asked of the computer has effects, in `files.h`, `terminal.h` and `connection.h`, and that
code decides nothing. All of it is on one thread. Waiting for a time and stopping are not there yet.

`packages/connection` shows how to add effects: a hidden `foreign module` with a few operations, each written in C and on
.NET, and ordinary Elm on top. Every operation that can wait has a time limit. In C it connects to addresses only, since
looking up a name can take longer than any limit.

Between two steps a program needs its task and what waits for the result, and nothing else. When memory has twice what was
needed the last time, those are copied to a second area and the first one is free. Types are not known while a program
runs. So a function value comes with what copies each thing it holds, and a result with what copies it. A value that is used
in several places is copied once. A long calculation gives nothing back until its step ends.

`PrimitiveTests` has answers that are written down for elm/core's functions, and `ElmNativeTests` asks for all of them in
C too. `letters.h` has the capital and small letters of .NET; `NativeLetters.fs` writes it.

`ElmNativeTests` runs one program with every task on .NET and in C, with the same input, and compares what it writes, its
exit code and its files. The one in C gives memory back at every step there and overwrites what it leaves. A second program
talks to a device that hangs, stops halfway, sends rubbish and breaks the connection.

## Calls of known functions

A function given to `List.map` was called through a general step that works for any function. When the compiler sees which
function it is, it now writes the method once more for that function, and calls it by name. The C compiler then makes one
loop of both. This also goes for your own functions that take a function, unless a loop gives them another one halfway.
`KnownCalls` finds where it pays.

## Next

1. A control loop that runs natively every 10 ms, and how late its scans are, beside the same loop on .NET.
2. One HTTP request through Axial as a compiled library.

## To find out by trying

Small trials, of which only what measurably helps is kept. They are judged by the time to an answer, by how much is
proved, and by how well AIs do with them in the evals.

- Machine code made for each function by dotelm itself and kept by fingerprint, against going through C.
- One shape for every program: its state, inputs, rules and outputs, and nothing else.
- Rules first: the tool searches for the code of a small function.
- Proofs that carry a short reason which is quick to check again.
- Pure steps in place of effects: events in, a new state and requests out, and one fixed loop that carries them out.
- No code generators: the compiler works out in advance what is already known, such as a message format.
