# dotelm

dotelm compiles Elm 0.19 to **native programs** and to **.NET**, with a prover, effect tracking and a simulation test
runner built in. The compiler is written in Elm itself, and runs as a native program.

| Target | What you get | Command |
| --- | --- | --- |
| Native, through C | one small program for Linux or Windows, with no .NET in it | `dotelm build --target c` |
| .NET | a library that C# and F# call, or a program | `dotelm build` |

Both are made from the same source, with the same proofs. Native programs have files, the terminal, TCP connections and
other programs. The web server, the control loop and libraries around .NET code work on .NET only
([targets.md](docs/targets.md)).

The expensive part of a change is often not writing it but knowing what it affects. In most languages, any call may
change shared state, throw, or do I/O, so a reviewer or a tool has to take the code behind the call into account. In Elm
it can't: functions are pure, there are no exceptions to catch and no nulls, and an effect is a value of type `Task`.
dotelm uses that to prove contracts, compare declared effects with real ones, and repeat after an edit only the checks
that the edit can affect.

It is made for:

- **Generated code**, where more arrives than anyone reviews line by line.
- **Logic where a fault is expensive**, such as control of equipment, money or permissions.
- **Parts of a .NET solution**, as a library that C# and F# call.

```elm
take : Int -> Int -> ( Int, Int )
take wanted onShelf =
    requires wanted >= 0 && onShelf >= 0
    returns ( taken, left )
    ensures taken + left == onShelf
    ensures left >= 0
    ensures taken == min wanted onShelf
    if wanted >= onShelf then
        ( onShelf, 0 )

    else
        ( wanted, onShelf - wanted )
```

`requires`, `ensures` and `invariant` state contracts. They are checked by an SMT solver (Z3) and by running compiled
code, and never change what a program does.

| Command | What it does |
| --- | --- |
| `dotelm check` | types, contracts and tests in one answer |
| `dotelm prove` | each contract: proved for all 64-bit inputs, refuted with arguments that show it, or not proved, with the number of cases that were run |
| `dotelm mutate` | changes the code in small steps and lists the changes that no contract notices |
| `dotelm build --release` | builds only when every contract is proved, or listed as an exception with a reason |

## What purity is used for

| Property of the language | What dotelm does with it |
| --- | --- |
| A function's result depends on its arguments alone | Proves contracts for all 64-bit inputs, and shows a counterexample from compiled code when one fails |
| No hidden dependencies | Keeps proofs and test results, and repeats only those that an edit can affect: about 0.1 s after an edit with the checker running, in 100 and in 100,000 lines ([measurements](docs/getting-started.md#the-checker-that-stays)) |
| Evaluation has no side effects | Checks and tests on several cores at once |
| Effects are values | Compares the declared `needs` of a function with what it reaches, and runs a `Task` in a simulated computer, with power cuts at moments that a seed picks |
| Control logic is a function of inputs and state | Replays a recorded run against the current code, and stops at the first different decision |
| Sharing can't be observed | In finished programs: fuses list pipelines, drops unused work, and updates records and arrays in place when nobody else holds them |

## Limits

- **Proofs cover a part of the language.** `Int`, `Bool`, records, lists and custom types are supported, and
  rules about all items of a `Dict` or `Set`. `Float`, `Array`, `Dict.get` and its like, and most functions on text are
  tested on samples, and reported as that.
- **A proof is relative to its contract,** and relies on the compiler and Z3 being right. `dotelm mutate` changes the
  code and lists the changes that no contract or test notices.
- **It is new.** It runs on Linux and Windows, and nothing uses it in production.

## Language additions

Besides contracts there are five ([language.md](docs/language.md)):

| Addition | For |
| --- | --- |
| `deriving Json` | code that a library writes for a type, such as reading it from JSON and writing it ([deriving.md](docs/deriving.md)) |
| `do` | steps one after another |
| `$"Order {number}"` | a text with values in it |
| `needs` | what a `Task` may reach outside ([below](#effects-task-and-needs)) |
| `_` | a part that is still to be written |

```elm
type alias Line =
    deriving Json
    { name : String, count : Int }


read : String -> Result String Line
read text =
    text |> Json.read lineFromJson
```

## Effects: `Task` and `needs`

A function that does something to the world gives a `Task`. The type says **that** it does something, and `needs` says
**what** it may reach:

```elm
line : String -> Int -> String
line name count =
    $"{count} {name}"


add : String -> Int -> Task String ()
add name count =
    needs FileSystem, Terminal
    do
        Files.appendLine "orders" (line name count) |> Task.mapError FileSystem.describe
        Terminal.writeLine "Saved."
```

| Part | What it says |
| --- | --- |
| `line` gives a `String`, no `Task` | it only calculates, and can reach nothing outside |
| `add` gives a `Task String ()` | it does something, can fail with a `String`, and gives nothing back |
| `needs FileSystem, Terminal` | it reaches files and the terminal, and nothing else, also through the functions that it calls |

`dotelm check` compares the line with what the function really reaches. With only `needs FileSystem` it says:

```text
src/Orders.elm:15:5: error E001
    add uses Terminal.writeLine
    expected needs with Terminal
    Add Terminal to this line, or do without Terminal.writeLine.
```

`dotelm check` asks for `needs` on what a module exposes and on `main`, and `dotelm check --fix` writes it. Of other
functions it works them out. The `Task` in the type is always there.

## Status

- **Elm's own packages work unchanged:** core, json, bytes, url, parser, regex, html, random, time, file and http.
- **The tool runs on Linux and Windows,** with .NET 10 or 11. A native program needs no .NET. macOS is not tested.
- **Packages** for Linux and Windows are on the [page of releases](https://github.com/adz/dotelm/releases/latest). How to
  install one is in [getting started](docs/getting-started.md).
- **The compiler is written in Elm,** and made into a program through C by itself.

## What you can make

| You want | Command |
| --- | --- |
| A library for C# or F# | `dotelm build --out Shop.dll` |
| One file for a computer without .NET | `dotelm build --as exe` |
| A small one that starts at once | `dotelm build --as exe --aot` |
| A program with no .NET in it, on Linux or Windows; part of the library is missing there | `dotelm build --target c` |

[Getting started](docs/getting-started.md#which-way-fits) has a table of what to use for what, and
[targets.md](docs/targets.md) compares these four.

## Speed

Ten small programs, compared with C# ([running-speed.md](docs/running-speed.md)):

| Beside C# that | Elm |
| --- | --- |
| never changes its data | is as fast or faster in seven, and takes 1.4 to 3 times as long in three |
| changes its data in place | is faster in one, and takes 2 to 47 times as long in nine |

## Starting a project

- `dotelm new shop` makes a small program.
- `dotelm new tank --template control_example` makes a program that controls equipment, with a pretend tank to try it
  on. The tank is .NET code, so this one needs the .NET SDK.

## With an AI agent

`dotelm new` writes instructions and guides for a coding agent into the project, and `dotelm mcp` serves the checks as
MCP tools. In a first comparison, one model built the same order desk in 8 steps:

| | Runs | Without a mistake | Million tokens |
| --- | --- | --- | --- |
| C# | 2 | 1 | 2.0 and 2.7 |
| dotelm, not asked for contracts | 3 | 3 | 1.5 to 2.4 |
| dotelm, asked for contracts | 1 | 1 | 5.4 |

This is one program, one model and few runs, and our guide was improved on these same steps, so it shows no advantage
yet. Contracts did cost more tokens, so `dotelm new` asks an agent for tests, and with
`--template control_example` for contracts too.

## Documentation

| Read | For |
| --- | --- |
| [Getting started](docs/getting-started.md) | Set up, prove a module, find a missing condition, build |
| [Library reference](docs/library/README.md) | Every module and function, with types and examples; also `dotelm docs` |
| [Commands](docs/commands.md) | Every command and its options |
| [Programs](docs/programs.md) | A whole small program: input, output, files and tests |
| [Web pages](docs/web.md) | A program that answers browsers: pages, forms and JSON |
| [The language](docs/language.md) | What source is accepted, and exactly what it means |
| [Code written for a type](docs/deriving.md) | `deriving Json`, and how to write such a library |
| [Grammar](docs/grammar.md) | The complete EBNF grammar of a source file, tied to the parser |
| [Control programs](docs/control.md) | Fixed scans, safe outputs on a fault, and a pretend machine to test against |
| [Modbus](docs/modbus.md) | Reading and writing devices over Modbus TCP |
| [Messages](docs/messages.md) | Reading and writing the bytes of a protocol, from a grammar |
| [Checks and proofs](docs/checks.md) | What each answer means and what it rests on |
| [Elm tests](docs/test.md) | Run unit, fuzz and snapshot tests with `dotelm test` |
| [Mutation testing](docs/mutate.md) | How strong your conditions are |
| [Answer and error codes](docs/codes.md) | Every code and its one meaning |
| [Editors](docs/editor.md) | Answers while you type, through the Language Server Protocol |
| [Tools for agents](docs/inspect.md) | MCP tools to look inside, run, check, prove and mutate a project |
| [Formatting](docs/format.md) | `dotelm format`: one layout for all Elm code |
| [Debugging](docs/debugging.md) | Breakpoints and faults at Elm source lines |
| [What a project becomes](docs/targets.md) | A program of its own or a part of a .NET one, and how to link libraries |
| [Elm in .NET](docs/dotnet.md) | Calling Elm from C# or F#, and building with MSBuild |
| [Calling .NET from Elm](docs/boundary.md) | A library around a NuGet package, from start to finish |
| [Packages](docs/packages.md) | `dotelm install`, and where Elm's packages differ from a browser |

## Licence

[Apache License 2.0](LICENSE). The Elm packages and tools of others that come with it keep their own licences, which
[THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) lists.

Maintainers start at [AGENTS.md](AGENTS.md). The open work is in [backlog/](backlog/).
