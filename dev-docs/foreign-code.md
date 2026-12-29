# Using .NET libraries from Elm

Scopes, the runtime on Axial, `dotelm bind` and hiding are built. `do` puts steps in order
([language.md](../docs/language.md#steps)). Stopping a calculation and collections without copying are not built. How to use what works is in [the boundary guide](../docs/boundary.md).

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

A `Task` is an Axial `Flow` (`src/DotElm.Tasks/Running.fs`), so that there is one runtime. What that file adds to Axial:

- One queue for the logic, and the end of a run: when no process and no message is left.
- A clock that skips, with one thread and a fixed order. A process there starts on its parent's thread, which
  `Flow.fork` does not offer.
- A `Seed` among the services, beside a clock that skips: it decides which of the things that are ready goes first, and at
  each effect something else may. The same seed gives the same run on every computer. Messages still reach the program's
  logic in the order they were sent. Waiting for something real is a fault then, as its end would come at another moment
  each time. `OrderTests.fs` runs 500 storms of processes that open, fail and are stopped this way.
- A simulated service may still work on another thread, inside `Flows.Simulated`: everything else stands still until it is
  back. `SimulatedDisk` in `packages/filesystem` is the first. It keeps apart what is written and what is safe, and the
  power can go off after any change. A new file is safe with its first flush, as on ext4, XFS and Btrfs; a new name and
  a removal are safe once the folder is flushed too, which `Files.writeAllTextAtomic` and `FileSystem.deleteFile` do.
- `Power` counts the changes of all simulated services and keeps the story of a run. `test-packages/simulate` gives all of
  this to a project's own tests. It lies apart from `packages` because it needs the test library, which a program does
  not have.
- A stopped process goes no further than its next step. Axial leaves that to each step.

## Inside and outside

Like a PLC. `update` runs alone, one message at a time, on a model that nothing else changes. Everything else may run in
parallel: tasks, what they wait for and heavy calculations, because Elm's values never change. One queue lies between
them. A run is repeated by delivering the same messages in the same order; what happens outside needs no fixed order.
A calculation works on the values it was given, so `update` decides whether its answer still applies.

A scan app, as in a PLC, is a wrapper around an ordinary program: it remembers inputs as they arrive and runs the logic
on each tick. That is a library, not another runtime.

Steps cost more than in the runner of our own that it replaced: 1,000,000 took 65 ms against 38. Work beside other work
gained: 32 heavy calculations took 135 ms against 928, because that runner had one thread.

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

Decided, not built:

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

A calculation can be stopped: decided, not built. Each loop counts its rounds, and every thousand or
so looks at the `CancellationToken` of the calculation on its thread. Stopping unwinds with an exception that Elm cannot
catch. Nothing can tell a long loop from one that never ends, so nothing is stopped by itself: only by a deadline the
program sets, by another process, or by the host. The slowdown is measured before this is kept.

Two threads can read the same values:

- A finished program changes a value in place only while it has one holder ([core.md](core.md)). What two threads can both
  reach has two, so it never changes again. A list's tail is written only by `ElmList.Builder`, before the list is handed on.
- Top-level values without type variables are all worked out in `Start`, on one thread, before anything runs.
  A generic one is worked out when first used, without a lock (`Assembler`): two threads may both work it
  out. That only costs time, because it is pure and its state is written after its value, both volatile. It would
  matter if a calculation were stopped halfway, which the checks for stopping must keep in mind.
- `Stack` counts its further threads per thread (`ThreadStatic`), so a deep calculation on a set-aside thread works.
  That thread needs the same 8 MB of stack.
