# Programs through C

`dotelm build --target c` makes a program that needs no .NET, through C. What works in one is in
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

`src/DotElm.InElm` is the whole compiler: errors, .NET programs, C, tests, proofs, the search for missing rules, and what an
editor asks. It is a native program, `compiler WISH FILES -- FILES`, that writes its answer as text. `Native.fs` starts it.

`last.c.gz` is the C of the last compiler that was good. A new `dotelm` compiles that with `gcc` or `clang`, and has it make
the C of the present one from its Elm source. The result is kept in `libraries/native/made`, under a name made from the
texts it consists of. When the language of the compiler's own source gets something new, that has to work in `last.c.gz` first:
`dotelm prepare --keep` writes a new one.

With [FTLC](https://rysana.com/ftlc) on the PATH as `ftlc`, that makes both of these compilers, and the one in the package
for Linux on x64. On a Ryzen AI 9 HX PRO 370, version 0.4.28 takes 1 s where `gcc -O1` takes 48 s. The compiler that it
makes writes the same bytes of its own program in 4.3 s, that of zig in 4.7 s and that of `gcc -O1` in 5.1 s.
What it refuses goes to `gcc` or `clang`. It writes the names of functions, which the message about calls without end needs,
only with `-g`. Programs of users default to gcc or Clang on Linux; `--cc` can select FTLC explicitly.

Proofs and the search for missing rules need a solver and running programs, which the compiler has not got. It asks for them
in a conversation: it writes questions, the tool answers, and the last thing it writes is the result
([prover.md](prover.md)).

What .NET offers reaches the compiler in Elm as text, which `Provided.fs` writes and `Provided.elm` reads. For a method
that has the types of its parameters and of its result, which must be those that the Elm signature asks for.

| Part | Modules | Tested by |
| --- | --- | --- |
| Lexer and parser | `Lexing`, `Reading`, `Parsing` | `CheckedPrograms.elm`, `GrammarTests` |
| Types, names and errors | `Resolve`, `Definitions`, `Infer`, `Coverage`, `Checking`, `Project` | `CheckedPrograms.elm`: 844 small programs with the errors each has to give |
| From checked modules to a plain core without syntax | `Core`, `Lower`, `Meanings` | `BehaviourTests`, `GenerateTests` |
| Faster core | `Joining`, `Shortcuts`, `Inlining`, `Needed`, `Specialised`, `Unwrapped`, `Marks`, `InPlace` | `MarksTests`, `ElmNativeTests` |
| Plain methods for what a program reaches | `Flat`, `Linking`, `Flattening` | the programs of all tests |
| From plain methods to .NET | `Instructions`, `Classes`, `Naming`, `Reached`, `Provided` | `AssembledTests`, and .NET's own verifier for every program |
| From plain methods to C | `Native`, `NativeCode`, `NativeLibrary`, `NativeText` | `ElmNativeTests`: one program with many small uses says the same on .NET, and this compiler makes the same compiler |
| Proofs | `Proof/*`, `Proving` | `ProofTests.elm`, `ChecksTests` and the other tests of proofs |
| Missing rules | `Changes`, `Missing` | `MissingTests.elm`, `MutationTests` |
| Editor, documentation, formatting | `Editor/*`, `Uses`, `Offered`, `Commented`, `Formatted`, `Layout`, `Box` | `EditorTests`, `DocsTests`, `FormatterTests` |
| Messages of a protocol | `Messages`, `Messages/*` | `MessageTests` |

For .NET the compiler writes the program as text, and `src/DotElm.Assembler` makes the file of it.

Through C, each module is parsed and checked in a work area of at most 11 MB. Only the result is copied out, and the next
module uses the area again. Without that it takes twice as long. Modules that do not import one another are checked at the
same time ([below](#several-cores)).

On a laptop with an Intel i5-10310U, from text to the finished .NET file, 100,000 lines take 3.0 s and 1.6 GB, and
`examples/modbus` takes 0.37 s (26 December 2026).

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

### The compiler on Windows

Nobody needs a C compiler on Windows: `dotelm prepare --for win-x64` makes `compiler-...-win-x64.exe` on Linux, with
[Zig](https://ziglang.org), and `scripts/package-windows.sh` puts it in a package. Zig holds Clang and all that a program for
Windows needs. MinGW's `gcc` makes one that is half as fast, as it reaches the variables of a thread through a call.

`dotelm build --target c --for win-x64` likewise cross-builds a user's program on Linux with Zig. Files, terminal arguments, and the console use Unicode Win32 calls; redirected terminal streams still use UTF-8. `connection.h` is Linux-only.

| | Linux | Windows |
| --- | --- | --- |
| Memory for an area (`areas.h`) | comes when an address is used | is asked for in steps of 4 MB, in `grow` |
| A question to a compiler that stays (`compiler.c`) | a copy of the process answers and ends | the same process answers, and its memory goes back to where it was |
| A fault while it answers | ends the copy | ends the compiler, and the tool starts another |
| Calls without end (`deep.h`) | the message names the function | the message has no name |
| The files it is given | words of the command | a file with a word on each line, as a command has at most 32,767 characters |

### When the compiler finds that it is wrong

A step may rely on what an earlier one has shown, such as that some branch of a `case` applies. Where that turns out to be
false, the step leaves a mark that says what is wrong, and gives those marks instead of a program. It never continues with
a made-up value.

### To clean up

The modules were written one by one after a compiler in F#, which is gone, so that both could be compared step by step. They
can have a shape of their own now:

- State that is handed from step to step by name in `Lower`.
- Functions with six or seven parameters.
- `Parsing`, `Infer`, `Definitions`, `Missing` and parts of `Proof`, which have more than 1,700 lines each.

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

There is one thread for each core that the program may use (`native/cores.h`), and not one for each processor that the
system counts. `DOTELM_THREADS` asks for another number. On a Ryzen AI 9 HX PRO 370, with 12 cores of two threads, 100,000 lines are done as fast with 12 threads as
with 24, in 490 MB in place of 650. Only an edit to a module that 100 others use takes 7% longer. A thread keeps up to 32 MB of
its area for the next item. With 8 MB the same work takes a tenth longer, and more than 32 MB makes nothing faster.

This only helps where the work is in a `List.map`. A fold needs the result of the item before, and so does a loop that
`Joining` made of a map and a fold. The compiler does its modules and methods with maps for that reason.

It writes each function of C apart from the others too. So the name of a function, a text or a row that is written only once
comes from what it is, and not from a count. When the compiler makes itself, that needs 2.8 GB in place of 4.4 GB.

For 100,000 lines, from the text to the finished .NET program as text, on a laptop with four cores:

| | Time | Memory |
| --- | --- | --- |
| Folds, without work areas for methods | 3.5 s | 3,000 MB |
| Maps, on one core | 2.9 s | 1,480 MB |
| Maps, on four cores | 1.8 s | 1,570 MB |

The memory of a program that carries out tasks moves between two steps. Within a step it does not, so there the threads
take pieces of the area that the program is using, and what they made moves along. The compiler that stays running is such
a program: after an edit to a module that 100 others use, it answers in 0.29 s instead of 0.62.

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

## Bytes

`Bytes` is a block in `bytes.h`: how many there are, and they themselves. An encoder writes into a block that nobody else
has yet. A decoder that runs out of bytes, or gives up, jumps from wherever it is to `bytes_decode`, which gives
`Nothing`. That jump never leaves a thread, since Elm's package lets no decoder reach the bytes of another from inside a
list that several cores work on. A part of a block is a copy of it, where .NET refers to the whole.

## Programs with effects

`Terminal`, `FileSystem` and `Connection`, which is TCP, work in C. A program is `Compiler.compiled` and `native/program.c` after it.
`Native.fs` does that for `dotelm build --target c`, and keeps the compiler as a program in `libraries/native/made`
beside the tool.

A task is a small record of what it is: a result, an error, a function for what comes after another task, or something to
ask of the computer. `carry_out` in `native/tasks.h` is a loop that does the first task and gives its result to the next
function. Only what is asked of the computer has effects, in `files.h`, `terminal.h` and `connection.h`, and that
code decides nothing. All of it is on one thread. `Process.sleep` waits on that thread. A cleanup frame in the task interpreter releases an owned file lock on success or failure, and moves with the continuations when memory is copied. Windows exclusive file handles and Linux `flock` interoperate with the respective .NET file-sharing implementation. `Time.now` reads the system clock and `Time.here` gives the current local offset, as on .NET. Concurrent Elm tasks and stopping them are not supported.

`ChildProcess` starts programs. `child_process_linux.h` waits for the input, both outputs and the end of the program in one
loop; on Windows threads of its own read and write, as pipes there cannot be waited for. A program that is stopped takes
with it all that it started, but one that ends by itself does not: a build server may go on. On Windows a job does that, and
when the caller is stopped as well. **Open:** on Linux nothing stops the program when its caller is killed, on .NET neither.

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
