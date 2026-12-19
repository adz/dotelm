# Architecture

## Stages

```text
source ─► parse ─► check ─► core ─┬─► IL ─► .NET assembly
                                  └─► anything else that reads programs
```

| Stage | Gives |
| --- | --- |
| Parse | A syntax tree with positions |
| Check | Names resolved, types inferred, patterns exhaustive/useful, or all independent diagnostics |
| **Core** | A small typed tree: no sugar, every name resolved, every node typed |
| Generate | A .NET assembly |

**Running code comes straight from core as .NET bytecode (IL)**, written with .NET's own library, with no C# and no Roslyn. The
same assembly serves a quick reload and a release. It can be loaded by the normal runtime, and IL is also what Native AOT and
IL-to-WebAssembly compilers take.

Nothing else checks what we write, so every assembly made in the tests goes through an IL verifier. To see what the compiler
did, print core.

**Core is the only representation consumed after lowering.** It describes Elm and holds nothing from .NET, so another target
stays possible. Code generation, a prover and the generated-code cache read it and nothing earlier. The checker temporarily
retains its typed surface tree and public interfaces for rechecking; these are not alternative inputs to generation. If a
stage after core needs the syntax tree, core is missing something.

The checker design is in [checker.md](checker.md), its exact F# boundary in [checker-contract.md](checker-contract.md).
The successful typed surface result supplies core with resolved identities, node/pattern types, quantified constraints and
instantiations, nominal constructors, recursive groups, grouped operators and source ranges. Core does no further inference.

## Fast answers

People and agents edit in a loop, so a fast, complete answer is part of the design from the start.

- **Checking is its own operation.** It generates no C# and starts no .NET compile.
- **The compiler stays running.** Commands ask a background process, which keeps what it knows between edits. The answer is the
  same as from a fresh run.
- **An edit rechecks only what it affects:** the module, then its importers only if what it exposes changed.
- **Every independent error is reported at once**, as readable text and as a short structured form with the same content: place,
  expected, found, likely fix.

Every stage after parsing takes its inputs as arguments and shares no mutable state, or none of this works. The resident
compiler owns immutable versioned snapshots; each request returns a new one. A private inference arena may mutate during one
call, but no cell escapes into an interface, typed tree or snapshot. Public checking interfaces are canonical semantic data,
not source hashes; changed private code does not invalidate importers. Related diagnostic locations have a separate index.

## The boundary with .NET

There is one, for everything outside pure Elm: elm/core's primitives, a decimal type, the clock, HTTP, and the loop that runs a
program.

### Foreign modules

A library describes its .NET part in Elm. In a `foreign module`, a type or signature with no body is implemented in .NET.

```elm
foreign module Decimal exposing (Decimal, add)

type Decimal

add : Decimal -> Decimal -> Decimal
```

The compiler generates a .NET interface from it. The author implements that in C# or F#, so a mismatch fails the build on one
side or the other. Elm is the source because every Elm type has a .NET form, and the reverse is not true.

Application code cannot contain a foreign module. It imports them like any others, so its imports list everything outside Elm
that it can ask for. The spellings `foreign module` and `effect type` are decided; their implementation is milestone 5, not
extra syntax to build in the checker milestone.

For now, authorised vendored sources receive explicit, reviewed kernel schemes and legacy-header additions from library
data ([kernel-types.md](kernel-types.md)). The checker validates all their Elm bodies, private helpers included. It neither
implements JavaScript nor guesses types for unknown kernels; this data is not a public foreign ABI.

### Effects are data

A foreign type can be marked as an **effect type**. A foreign function that returns one does nothing when called. It builds a
value that says what was asked: the module, the function and its arguments.

```elm
foreign module Task exposing (Task, succeed, andThen)

effect type Task x a

succeed : a -> Task x a
andThen : (a -> Task x b) -> Task x a -> Task x b
```

```elm
foreign module Clock exposing (now)

import Task exposing (Task)

now : Task x Int        -- another module may add to an effect type
```

An **interpreter**, written in .NET, gives an effect type its meaning. A module that adds to the type supplies a handler for
what it added. Swap the interpreter or a handler and the same program runs against a real clock, a simulated one, or a log.

`Task`, `Cmd` and `Sub` are effect types in a library. The compiler does not know them.

### A program is data too

`main` is a value, and a program type is an effect type like any other:

```elm
main : Program () Model Msg
main =
    Program.worker { init = init, update = update, subscriptions = subscriptions }
```

A .NET host does one thing: it hands a value to the interpreter for its type.

```csharp
await host.Run(Main.main);
```

**A host never calls `init` or `update` itself.** Ordering, when effects start and what may be recorded are the interpreter's
job, in one place. If each host wrote that loop, each would get it slightly differently, and the compiler would be tied to one
shape of program. A fixed-cycle controller, a command-line tool and a batch job are other program types, with other fields and
other interpreters, and need no change here.

### .NET calls Elm

Exposed pure functions are ordinary .NET methods on plain values. One table maps Elm types to .NET types, used for these calls,
for foreign modules and for effect values alike.

### Time and randomness

Interpreters and handlers never read the system clock or a global random source. They get both from the context they are run
with. Whoever runs the program can then make any run repeatable, library code included.

## Open

- Whether IL beats generating C# for Roslyn on real Elm shapes, in time to reload without losing running speed. The trial in
  `docs/tasks/03-backend-trial.md` answers this. If it does not, C# and Roslyn are the fallback.
- Whether a small interpreter for core is needed, for devices that cannot load new code. Only if such a device is wanted.

- How a handler sees a generic argument: the function in `andThen` takes a type known only to that call. It must need no
  reflection. Milestone 5 settles it.
- Whether effect values must be serialisable. Arguments can be; functions inside them cannot.
