# dotelm

A compiler for Elm 0.19 that targets .NET, with a prover built in. Elm code becomes an ordinary .NET assembly, and the
conditions you write beside it are proved for every input before release.

```elm
take : Int -> Int -> ( Int, Int )
take wanted onShelf =
    requires wanted >= 0 && onShelf >= 0
    ensures Tuple.first result + Tuple.second result == onShelf
    ensures Tuple.second result >= 0
    if wanted >= onShelf then
        ( onShelf, 0 )

    else
        ( wanted, onShelf - wanted )
```

`requires`, `ensures` and `invariant` are conditions, and they never change what a program does. The other additions to Elm
save writing: `do` for steps one after another, `$"Order {number}"` for a text with values in it, `needs` for what a
function may reach, and `_` for a part that is still to be written ([language.md](docs/language.md)).
`dotelm prove` answers each one: proved for every 64-bit input, or failing with arguments that show it in compiled code,
or not yet proved with how much was tested. `dotelm mutate` breaks the code on purpose to find conditions too weak to
notice, and `dotelm build --release` refuses to build until everything is proved or listed as an exception with a reason.

**Status:** Elm programs compile and run with Elm's own packages unchanged: core, json, bytes, url, parser, regex, html,
random, time, file and http. In ten small tests, seven run as fast as C# with collections that never change, or faster, as compiled Elm changes
values in place when nobody else can see them. The other three take 1.4 to 3 times as long. C# that changes its data in
place is 2 to 47 times faster in nine of the ten; Elm wins where list functions become one loop
([running-speed.md](docs/running-speed.md)). It runs on Linux with .NET 10 or 11. There is no package to download yet:
`scripts/install.sh` makes it from this repository and installs it.

**Programs that run by themselves:** `dotelm build --as exe` makes one file for a computer without .NET, and with `--aot` a
small one that starts at once. `--target c` makes one through C, without any .NET, on Linux so far. The compiler
itself is written in Elm and made that way. Part of the library is still missing for `--target c`
([targets.md](docs/targets.md)). The .NET output stays, for programs that live in a .NET host.

Start with `dotelm new shop`. Its instructions ask an AI agent for a program and tests. Conditions are there for the
parts where a mistake costs much. `dotelm new tank --control` makes a program that controls equipment, and does ask for
them.

**With an AI agent:** in a first comparison, one model built the same order desk step by step in C# and in dotelm, 8 steps
in all.

| | Runs | Without a mistake | Million tokens |
| --- | --- | --- | --- |
| C# | 2 | 1 | 2.0 and 2.7 |
| dotelm, not asked for conditions | 3 | 3 | 1.5 to 2.4 |
| dotelm, asked for conditions | 1 | 1 | 5.4 |

That is one kind of program, one model and few runs, and our guide was improved on these same steps. So it is a first
sign and no proof.

| Read | For |
| --- | --- |
| [Getting started](docs/getting-started.md) | Set up, prove a module, find a missing condition, build |
| [Library reference](docs/library/README.md) | Every module and function, with types and examples; also `dotelm docs` |
| [Commands](docs/commands.md) | Every command and its options |
| [Programs](docs/programs.md) | A whole small program: input, output, files and tests |
| [Web pages](docs/web.md) | A program that answers browsers: pages, forms and JSON |
| [The language](docs/language.md) | What source is accepted, and exactly what it means |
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

Maintainers start at [AGENTS.md](AGENTS.md) and [dev-docs/](dev-docs/plan.md).
