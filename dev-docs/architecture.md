# Architecture

## What belongs where

| Part | What it is | What it does not know |
| --- | --- | --- |
| Elm program | Logic, state and rules, written by the user | How it is started, deployed or replaced |
| Runtime | Runs one program: timers, the control loop, connectors, safe outputs when it stops | Other programs, versions, the compiler |
| dotelm | The developer's tool: compile, check, test, and run while someone edits | Servers, deployments, users |
| Platform | A hosted product, not in this repository and not started: which version of which program runs where, starting, stopping and replacing them, configuration, a user interface | The inside of a program |

A platform needs three things from a program: to start it, to stop it so that it ends safely, and to hear whether it is well.
It gives each program a process of its own, so that no program can take it down.

A program gets a new version by unloading it and loading the new one, while other programs go on: the old version makes its
outputs safe, closes every connection and ends, and the new one starts as if for the first time. No state is carried over,
and no compiler is needed there. `dotelm run --watch` does this while someone edits.

## Stages

```text
source ─► parse ─► check ─► core ─┬─► IL ─► .NET assembly
                                  ├─► proofs
                                  └─► C ─► native program
```

| Stage | Gives |
| --- | --- |
| Parse | A syntax tree with positions |
| Check | Names resolved, types inferred, patterns exhaustive/useful, or all independent diagnostics |
| **Core** | A small typed tree: no sugar, every name resolved, every node typed |
| Generate | A .NET assembly, or C for a native program |

**Running code comes straight from core as .NET bytecode (IL)**, written with .NET's own library, with no C# and no Roslyn. The
same assembly serves a quick reload and a release. It can be loaded by the normal runtime, and IL is also what Native AOT and
IL-to-WebAssembly compilers take.

Nothing else checks what we write, so every assembly made in the tests goes through an IL verifier. To see what the compiler
did, print core.

**Core is the only representation consumed after lowering.** It describes Elm and holds nothing from .NET, so another target
stays possible. Code generation, a prover and the generated-code cache read it and nothing earlier. The checker temporarily
retains its typed surface tree and public interfaces for rechecking; these are not alternative inputs to generation. If a
stage after core needs the syntax tree, core is missing something.

The checker design is in [checker.md](checker.md). Its types are in `Checked.elm`.
The successful typed surface result supplies core with resolved identities, node/pattern types, quantified constraints and
instantiations, nominal constructors, recursive groups, grouped operators and source ranges. Core does no further inference.

## Fast answers

People and agents edit in a loop, so a fast, complete answer is part of the design from the start.

- **Checking Elm is its own operation.** It generates no C# and starts no .NET compile. The CLI prepares the .NET
  parts of a library separately, including wrappers for inline bindings.
- **Commands ask a background process**, which keeps the project's text and reads only the files that changed.
- **For editors and `dotelm serve` one compiler stays running** (`Staying.fs`, wish `stay`). It checks the whole project once
  and remembers each module. After an edit it checks only the changed modules and those that import one whose types changed.
  It answers each question in a copy of itself (`fork`) that then ends, so an answer cannot depend on the questions before it
  and nothing has to be given back. What it cannot answer, a new compiler does.
- **For `dotelm check` another one stays that also proves** (wish `stay --rules`, `Proof/Again.elm`). After an edit it proves again
  what is said of the functions that changed or that use one of those, and what had no proof. The other answers stay. After an
  edit to a type, or with a rule of a type in the project, everything is proved again.
- **The same one makes the program of the tests again** (`testsAgain` in `Compiler.elm`), of only the tests that the edit can
  reach and those that did not pass at its start. The others keep what they gave.
- **A wrong answer that stays is worse than a slow one.** So `ProvingAgainTests.fs` compares every answer after random edits with
  that of a new compiler.
- **A build makes one assembly of the whole program,** and loads it in a fresh collectible load context.
- **Every independent error is reported at once**, as readable text and as a short structured form with the same content: place,
  expected, found, likely fix.

The compiler is Elm, so a stage can only know what it is given. That is what lets modules be checked, and methods be made, on
all cores at once.

## The boundary with .NET

There is one, for everything outside pure Elm: elm/core's primitives, a decimal type, the clock, HTTP, and the loop that runs a
program.

### Foreign bindings

An ordinary library function can use a `dotnet` body to name the member it implements. It uses the same boundary as a
`foreign module`, in which types or signatures without bodies are supplied by .NET.

```elm
foreign module Decimal exposing (Decimal, add)

type Decimal

add : Decimal -> Decimal -> Decimal
add =
    pure
```

An attribute on a .NET method says which signature it implements, and the compiler compares the two when it makes a program. Elm is
the source because every Elm type has a .NET form, and the reverse is not true. [boundary.md](../docs/boundary.md) has the details.

Application code cannot contain a foreign module. It imports them like any others, so its imports list everything outside Elm
that it can ask for. Vendored sources that use JavaScript get reviewed signatures from library data
([kernel-types.md](kernel-types.md)) and the same kind of .NET method.

### Effects are data

A foreign function that asks for something to be done returns a description of it, and does nothing. An **interpreter**, written in
.NET, does the work, with services it is given: a real clock or a simulated one, a database, a log. The compiler lists the
services that a program can need, and a program that is not given them all does not start.

`Task`, `Cmd` and `Sub` are types in a library. The compiler does not know them.

### A program is data too

`main` is a value, and its type is a library's:

```elm
main : Program () Model Msg
main =
    Platform.worker { init = init, update = update, subscriptions = subscriptions }
```

A .NET host does one thing: it runs the value with services.

```csharp
await Host.Run(image, services);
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

- Whether a small interpreter for core is needed, for devices that cannot load new code. Only if such a device is wanted.

- Whether effect values must be serialisable. Arguments can be; functions inside them cannot.
