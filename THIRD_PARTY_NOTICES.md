# Third-party notices

dotelm itself has the Apache License 2.0, in `LICENSE`. What follows is the work of others, with licences of their own.

`vendor/elm-*` holds unmodified copies of the elm/\* packages: core, json, time, random, bytes, url, file, http, html,
virtual-dom, parser and regex.
Copyright Evan Czaplicki, BSD-3-Clause. Each folder has its LICENSE, and SOURCE.txt with its origin and commit.

`vendor/elm-explorations-test` holds elm-explorations/test 1.2.1, unchanged.
Copyright the elm-test contributors, BSD-3-Clause; its LICENSE and SOURCE.txt are included.

The check solver uses the Z3 theorem prover, MIT licence, downloaded pinned to 5.5.0 by `scripts/restore-z3.sh`
or `devenv.nix` (kept out of git). See https://github.com/Z3Prover/z3 .

The package of dotelm, and programs made with it, have these .NET libraries in them:

| Library | Copyright | Licence |
| --- | --- | --- |
| Axial, with .Console, .FileSystem, .Network, .Process and .Telemetry | Adam Davies | Apache-2.0 |
| Fable.Core | Alfonso García-Caro and contributors | MIT |
| FSharp.Core | Microsoft Corporation | MIT |
| System.IO.Ports, which Axial.Network uses for serial lines | .NET Foundation and Contributors | MIT |

The compiler accepts a language based on Elm 0.19. It is not affiliated with or endorsed by the Elm project.

The layout of Elm code follows elm-format 0.8.8, BSD-3-Clause licence. `tests/DotElm.Tests/fixtures/layouts.jsonl` has
layouts that it made. See https://github.com/avh4/elm-format .

F# is formatted by Fantomas 7.0.5, Apache-2.0, and C# by CSharpier 1.4.3, MIT; both are pinned in
`.config/dotnet-tools.json` and restored with `dotnet tool restore`. See https://github.com/fsprojects/fantomas
and https://github.com/belav/csharpier .

The tests compare the prover with Dafny 4.11.0, MIT, pinned in the same file. It is no part of the package. See
https://github.com/dafny-lang/dafny .

Python is formatted by ruff 0.17.8, MIT, and shell by shfmt 3.15.0, BSD-3-Clause; both are pinned in
`mise.toml`, and `devenv test` holds the devenv shell to the same versions. See https://github.com/astral-sh/ruff and
https://github.com/mvdan/sh .
