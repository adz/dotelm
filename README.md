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

`requires`, `ensures` and `invariant` are the only additions to Elm, and they never change what a program does.
`dotelm prove` answers each one: proved for every 64-bit input, or failing with arguments that show it in compiled code,
or not yet proved with how much was tested. `dotelm mutate` breaks the code on purpose to find conditions too weak to
notice, and `dotelm build --release` refuses to build until everything is proved or listed as an exception with a reason.

**Status:** Elm programs compile and run with Elm's own packages unchanged: core, json, bytes, url, random, time, file and
http. Compiled code takes between 0.6 and 3.2 times as long as C# for the same job, depending on the program
([running-speed.md](docs/running-speed.md)). There is no packaged release yet; on Linux,
`scripts/install.sh` installs it from this repository.

Start with `dotelm new shop`, or `dotelm new tank --control` for a program that controls equipment.

| Read | For |
| --- | --- |
| [Getting started](docs/getting-started.md) | Set up, prove a module, find a missing condition, build |
| [Library reference](docs/library/README.md) | Every module and function, with types and examples; also `dotelm docs` |
| [The language](docs/language.md) | What source is accepted, and exactly what it means |
| [Control programs](docs/control.md) | Fixed scans, safe outputs on a fault, and a pretend machine to test against |
| [Modbus](docs/modbus.md) | Reading and writing devices over Modbus TCP |
| [Checks and proofs](docs/checks.md) | What each answer means and what it rests on |
| [Elm tests](docs/test.md) | Run unit, fuzz and snapshot tests with `dotelm test` |
| [Mutation testing](docs/mutate.md) | How strong your conditions are |
| [Answer and error codes](docs/codes.md) | Every code and its one meaning |
| [Editors](docs/editor.md) | Answers while you type, through the Language Server Protocol |
| [Tools for agents](docs/inspect.md) | MCP tools to look inside, run, check, prove and mutate a project |
| [Formatting](docs/format.md) | `dotelm format` with the pinned elm-format |
| [Debugging](docs/debugging.md) | Breakpoints and faults at Elm source lines |
| [Elm in .NET](docs/dotnet.md) | Calling Elm from C# or F#, and building with MSBuild |
| [The .NET boundary](docs/boundary.md) | Writing a library with a .NET side |
| [Elm's packages on .NET](docs/packages.md) | Where they differ from a browser |

Maintainers start at [AGENTS.md](AGENTS.md) and [dev-docs/](dev-docs/plan.md).
