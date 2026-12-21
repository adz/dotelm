# dotelm

A compiler for the Elm 0.19 language that targets .NET. Elm code becomes an ordinary .NET assembly, and anything outside
pure Elm is implemented in .NET behind a checked boundary.

**Status:** it compiles Elm programs and runs them, with Elm's own packages unchanged: core, json, bytes, url, random, time, file and http.
[examples/web](examples/web/README.md) is a small web app with SQLite. [docs/plan.md](dev-docs/plan.md) has what comes next.

| Read | For |
| --- | --- |
| [docs/language.md](docs/language.md) | What source is accepted, and exactly what it means |
| [docs/architecture.md](dev-docs/architecture.md) | The stages, and the boundary with .NET |
| [docs/boundary.md](docs/boundary.md) | Writing a library with a .NET side, and running a program |
| [docs/packages.md](docs/packages.md) | Where Elm's packages differ from a browser |
| [docs/dotnet.md](docs/dotnet.md) | Using an Elm project from C# or F# |
| [docs/editor.md](docs/editor.md) | Connecting an editor |
| [docs/plan.md](dev-docs/plan.md) | Milestones, and what proves each one |
| [AGENTS.md](AGENTS.md) | How to work here |
