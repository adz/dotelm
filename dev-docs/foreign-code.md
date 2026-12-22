# Using .NET libraries from Elm

The design agreed on 22 December 2026 for milestone 16 of [plan.md](plan.md). Scopes and a first `dotelm bind` are
built; the rest is not.
What works today is in [the boundary guide](../docs/boundary.md).

The question: how does a program use any .NET library without losing what Elm promises? A .NET method does not say
whether it changes something, what it throws, or whether its nulls are meant.

## Scopes

A task that opens something says how to close it. It is closed when the process that opened it ends, or the scope around
it: these are Axial's scopes. Every command of a program is a process, so whatever is forgotten is open no longer than that.

1. Everything is closed once, in reverse order.
2. That happens after success, failure and stopping alike.
3. Nothing goes on until closing has finished. Whoever stops a process waits, also for work that still uses what is open.
4. What goes wrong while closing is reported, after the rest is closed.

Using something after its scope has closed is an error value. Elm's types cannot prevent it.

**Rejected:** a `withConnection` function for each thing that closes. It nests, holds one thing at a time, and cannot
hand what it opened to its caller.

## The runtime

A `Task` is an Axial `Flow` since 23 December 2026 (`src/DotElm.Tasks/Running.fs`). It replaced a runner of our own, whose
processes took turns on one thread. What that file adds to Axial:

- One queue for the logic, and the end of a run: when no process and no message is left.
- A clock that skips, with one thread and a fixed order. A process there starts on its parent's thread, which
  `Flow.fork` does not offer.
- A stopped process goes no further than its next step. Axial leaves that to each step.

## Inside and outside

Like a PLC. `update` runs alone, one message at a time, on a model that nothing else changes. Everything else may run in
parallel: tasks, what they wait for and heavy calculations, because Elm's values never change. One queue lies between
them. A run is repeated by delivering the same messages in the same order; what happens outside needs no fixed order.
A calculation works on the values it was given, so `update` decides whether its answer still applies.

A scan app, as in a PLC, is a wrapper around an ordinary program: it remembers inputs as they arrive and runs the logic
on each tick. That is a library, not another runtime.

### The trial of Axial 0.17, 22 December 2026

The same programs on both, on 8 cores, medians. The code is not in this repository.

| | Runner here | Axial |
| --- | --- | --- |
| 1,000,000 steps | 38 ms | 65 ms |
| 1,000,000 finished .NET calls | 113 ms | 130 ms |
| 100,000 .NET calls that wait | 181 ms | 97 ms |
| 100,000 processes started | 187 ms | 348 ms |
| 100,000 steps nested to the left | 20 ms | 192 ms |
| 32 heavy calculations | 928 ms | 135 ms |
| First run in a new process, without and with a native build | 18, 0.4 ms | 27, 0.4 ms |

- Stopped halfway in about 1,300 of 2,000 runs with 16 parallel branches: everything opened was closed each time.
- A native build works (5 MB for both runners together).
- Repeating a run: Axial's own test clock gave a different order each time. With one thread, a clock of ours and processes
  started on that thread, 1,000 processes gave the same order in all runs. `Flow.fork` cannot be used for that: it always
  starts on .NET's shared threads.
- Each program would also need Axial (1.1 MB) and FSharp.Core (2.4 MB).
- The scope tests passed on Axial unchanged, and the runtime became about 200 lines shorter.

### Later: Axial's rules in Elm

Which things close and in what order, who waits for whom, and what a queue may do can be written in Elm and proved, as the
transaction in the web example is. Pure Elm needs only `DotElm.Runtime`, so Axial could use it without a circle. The first
step is to test Axial's F# against such a model. Threads, timers and races stay in F# and need its torture tests.

## Generated bindings

A list names the .NET methods wanted, what to call them, which effect each has and which are pure. From it a command
writes an Elm module and the .NET code for it. Both are kept in the repository and can be read.

| .NET | Elm |
| --- | --- |
| a class | a type that cannot be looked into |
| any method, async or not | a `Task`, unless the list says it is pure |
| an exception | one `Failure`: its name, code and message |
| a pure method that can throw | a `Result` |
| `string?`, `int?` | `Maybe` |
| `string` in a library that marks its nulls | `String`, checked: a null all the same is a failure |
| `string` in a library that does not | `Maybe`, unless the list says it is never null |
| what cannot be translated | nothing, and the reason is given |

What a method can throw is not in its metadata and cannot be worked out reliably, so everything is caught.
A method wrongly called pure could make a proof false. One wrongly called a `Task` only costs convenience.

Built (`src/DotElm.Cli/Bind.fs`, runtime part `src/DotElm.Core/Bound.cs`, example `examples/files`): numbers, floats,
`Bool`, `String`, arrays and generic collections as `List`, dictionaries, enums, `Nullable<T>`, listed classes, generic
methods and classes with their types given, constructors, instance and static methods, `Task` and `ValueTask`.
Not yet: records, callbacks, and `Needs` for bound methods, so a test cannot give another implementation (hiding does that).

Built (`src/DotElm.Core/Handle.cs`): an object that has to be closed is held by a handle, opened in a scope. The handle
refuses calls after closing and lets one call in at a time, unless the list says `"shared"`. Elm's types cannot do this:
it would take linear types, which existing packages know nothing of. A limited form is possible later, for types marked
in a foreign module only: each used at most once, not passed to generic functions, not caught by a function that may
run twice.

Built (`examples/web/library/src/Transaction`): a proved protocol. The prover cannot look inside a `Task`, so the order of
calls is data: `op` says the next call and `next` takes the reply. This is the design of Elm's scheduler, with what comes
next as data too. It is for work where a wrong order can damage data; everything else keeps steps and handles.

Decided on 22 December 2026, not built:

- *Collections without copying*, on request: `ElmList<T>` in the signature of a library's own .NET code, and .NET's
  immutable collections as types that Elm reads through functions. The default stays a copy into a `List`, which a
  proof can look into.

Each call that is not pure has an effect, a word from the list or else its .NET class. `dotelm effects` reports those in
reach of `main`, with the services needed. It only informs. Asking the host to grant an effect can be added on top.

## Hiding

Built: a library may not expose a generated module (R020, from the lists beside its elm.json), nor show one of its types
in anything it exposes (R021). Types of a foreign module written by hand are not covered, such as `Sqlite.Value`.

A library that is not allowed to expose a generated module, or a .NET type in anything it exposes, has to offer
something of its own: a record of functions such as `{ save : Order -> Task Problem Int }`. The program passes it as an
argument, and a test passes another. An extensible record shows what a function needs, and the compiler infers it:

```elm
checkout : { r | orders : Orders, payments : Payments } -> Cart -> Task Problem Receipt
```

Steps that must happen together, such as a transaction, are one function of the library.
Open question: a library can offer a `Task` that asks for nothing, and then the type does not show what it touches.

**Rejected:** a `Flow` that carries the record. A trial inferred the same needs, but an argument does that already.

## Threads and stopping

- Waiting stays on the threads .NET shares.
- A call that blocks gets a thread of its own. The generator sees which methods are not async.
- A long calculation in Elm is given to a few threads set aside, on request. Steps that take long are reported by name.

The user decided on 22 December 2026 that a calculation can be stopped. Each loop counts its rounds, and every thousand or
so looks at the `CancellationToken` of the calculation on its thread. Stopping unwinds with an exception that Elm cannot
catch. Nothing can tell a long loop from one that never ends, so nothing is stopped by itself: only by a deadline the
program sets, by another process, or by the host. The slowdown is measured before this is kept.
Whether two threads can read the same values, looked into on 22 December 2026 by reading the runtime:

- Yes for what a program has made. Lists, arrays, records, custom types and text never change once made; `Dict`
  and `Set` are Elm code over those. A list's tail is written only by `ElmList.Builder`, before the list is handed on.
- Top-level values without type variables are all worked out in `Start`, on one thread, before anything runs.
  A generic one is worked out when first used, without a lock (`Emit.WriteAccessor`): two threads may both work it
  out. That only costs time, because it is pure and its state is written after its value, both volatile. It would
  matter if a calculation were stopped halfway, which the checks for stopping must keep in mind.
- `Stack` counts its further threads per thread (`ThreadStatic`), so a deep calculation on a set-aside thread works.
  That thread needs the same 8 MB of stack.

## Steps in order

`Task.andThen` nests. A notation that only turns into `andThen` would read better, but elm-format, editors and other
tools reject it. Code that calls .NET builds only here anyway. It is decided on the web example's database code, written
with the parts above.

## A language of our own

An idea for later: Elm with effects in the types, as in Koka, such as `<Orders, Payments>`. The records above are the
same effects, so nothing here stands in its way.
