# Getting started

This walks through one small Elm module: stating what it promises, checking it, finding a promise that is missing, and
building it for .NET.

## Which way fits

| You want | Use | Read |
| --- | --- | --- |
| An ordinary program: files, a terminal, web pages | `dotelm new`, and packages with `dotelm install` | [programs.md](programs.md), [web.md](web.md) |
| A program that controls equipment | `dotelm new NAME --template control_example` | [control.md](control.md), [modbus.md](modbus.md) |
| A .NET library in your Elm program | `dotelm bind`, which writes the .NET side | [boundary.md](boundary.md) |
| .NET code that `bind` cannot make | A `foreign module`, and its .NET side in C# or F# | [foreign.md](foreign.md) |
| Elm functions in a C# or F# program | `dotelm build`, or `ElmProject` in that solution | [dotnet.md](dotnet.md) |
| One file for a computer without .NET | `dotelm build --as exe`, and `--aot` for a small one | [targets.md](targets.md) |
| A program with no .NET in it at all | `dotelm build --target c`; part of the library is missing there | [targets.md](targets.md#what-works-where) |

## Set up

dotelm runs on Linux and Windows. All it needs there is .NET 10 or 11: the SDK, or at least its ASP.NET Core runtime.
Take the SDK for a project with .NET code of its own, such as the example of a control program
([what else you need](#what-else-you-need)).

| System | From | Package |
| --- | --- | --- |
| Linux on x64 | Debian 12, Ubuntu 22.04 | `dotelm-linux-x64.tar.gz` |
| Linux on arm64 | the same; proving needs Debian 13 or Ubuntu 24.04 | `dotelm-linux-arm64.tar.gz` |
| Windows on x64 | Windows 10 | `dotelm-win-x64.zip` |

The packages are on the [page of releases](https://github.com/adz/dotelm/releases/latest), each with its SHA-256 sum. You
need [.NET](https://dotnet.microsoft.com/download) 10 or 11 to run dotelm.

On Linux, for arm64 with `arm64` in place of `x64`:

```bash
curl -LO https://github.com/adz/dotelm/releases/latest/download/dotelm-linux-x64.tar.gz
mkdir -p ~/.local/share ~/.local/bin
tar -xzf dotelm-linux-x64.tar.gz -C ~/.local/share
ln -s ~/.local/share/dotelm/dotelm ~/.local/bin/dotelm
dotelm --version
```

On Windows, unpack `dotelm-win-x64.zip` anywhere and put its folder on the PATH ([on Windows](#on-windows)).

`dotelm upgrade` puts the newest release in its place.

### On NixOS, or with Nix

The flake of this repository makes dotelm from its source, for Linux on x64. It brings its own .NET, prover and C
compiler, so nothing else is needed. The first time takes some minutes, most of it downloading.

| To do this | Run or write |
| --- | --- |
| Try it | `nix run github:adz/dotelm -- --version` |
| Install it for you alone | `nix profile add github:adz/dotelm` |
| Stay with one state of the repository | `github:adz/dotelm/COMMIT` in place of `github:adz/dotelm` |
| Have it in a system or Home Manager flake | the input below, and `dotelm.packages.x86_64-linux.default` in the list of packages |

```nix
inputs.dotelm.url = "github:adz/dotelm";
```

The release 0.2.0 has no flake yet, so this takes the newest state of the repository; `flake.lock` keeps it until you
run `nix flake update`. There is an overlay too, `dotelm.overlays.default`. Nix puts a newer version in its place, not
`dotelm upgrade`. For `dotelm build --as exe`, set `DOTNET_ROOT` to a .NET SDK: what comes with it only runs programs.

### Making it from this repository

Whoever only uses dotelm can skip this. On Linux you need the .NET SDK that `global.json` names, gcc or clang, and a
connection for the pinned z3 prover, whose SHA-256 sum is checked. With [zig](https://ziglang.org/download) the compiler
gets a tenth faster. `scripts/install.sh` then makes dotelm and installs it for you alone, in a few minutes.

| To do this | Run |
| --- | --- |
| Install in `~/.local/share/dotelm`, with the command in `~/.local/bin` | `scripts/install.sh` |
| Install somewhere else | `scripts/install.sh /opt/dotelm` |
| Install again after an update of the repository | the same command |
| Only make the package, `artifacts/dotelm-linux-x64.tar.gz` | `scripts/package.sh` |
| See which one you have, and from which commit | `dotelm --version` |
| Put a newer package in its place | `dotelm upgrade --from dotelm-linux-x64.tar.gz` |
| Put the newest release in its place | `dotelm upgrade` |

`upgrade` unpacks the new one and tries it first, so the old one stays when something is wrong.

### With NuGet, one version for each project

`scripts/nuget.sh` makes dotelm as a .NET tool for this computer, in `artifacts/nuget`, and publishes nothing. It needs
the .NET SDK 10 or later, also where the tool is used. What is in it is the same as in the package above.

| To do this | Run |
| --- | --- |
| Make it, and name its version in the `dotnet-tools.json` of a project | `scripts/nuget.sh ../shop` |
| Make it for Windows too, on Linux with zig | `scripts/nuget.sh --windows` |
| Use that version, in the folder of the project | `dotnet dotelm check --project .` |
| Have a command that starts sooner, in a folder of your choice | `dotnet tool install dotelm --tool-path DIR --version VERSION --add-source artifacts/nuget` |

`dotnet dotelm` starts the .NET SDK first, which takes a tenth of a second longer each time. That does not matter in a
build, and does while you work. NuGet puts a newer version in its place, not `dotelm upgrade`.

### On another computer

The package holds one folder with the compiler, the prover and the libraries. Nothing is built there. Unpack it
anywhere, also where only an administrator can write, and put a link to it on the PATH:

```bash
tar -xzf dotelm-linux-x64.tar.gz -C ~/.local/share
ln -s ~/.local/share/dotelm/dotelm ~/.local/bin/dotelm
```

A Linux package that you made yourself is for systems like yours: the C library (glibc) has to be at least as new, and one
made on NixOS runs only there. Those that GitHub makes are for all systems in the table above.

### On Windows

`scripts/package-windows.sh` makes `artifacts/dotelm-win-x64.zip` on Linux, with [zig](https://ziglang.org/download). Unpack
it anywhere on 64-bit Windows, put its folder on the PATH, and use `dotelm` as on Linux. It needs .NET 10 or 11 and no C
compiler. Each release is tried on a real one.

What is different there:

- No checker stays in the background, so `dotelm check` begins anew each time.
- `dotelm build --target c` uses Zig for Windows x64. On Linux, add `--for win-x64` to make the same kind of program.

### What else you need

| To do this | You also need |
| --- | --- |
| Check, prove, test, run and build Elm | Nothing |
| The same in a project with F# or C# code of its own, such as `dotelm new tank --template control_example` makes | The .NET SDK |
| Make a program that runs without .NET installed: `dotelm build --as exe` | The .NET SDK; with `--aot` gcc or clang too |
| Make one without any .NET: `dotelm build --target c` | gcc or clang on Linux, Zig for Windows |

In such a project, `dotelm install` and `dotelm format` do without the SDK. Checking, proving, testing, running and
building make its .NET code first, and keep it in `obj/`. Until that code changes, they then do without the SDK too.

`dotelm` uses the .NET that `DOTNET_ROOT` names, or else the first one with version 10 or 11 on the PATH or in the usual
folders. Where that one has both versions, it runs on 10.

## Start

```bash
dotelm new shop
cd shop
dotelm run --project . -- 4200
dotelm test --project .
```

- **`dotelm new`** makes a small program with two tests and instructions for coding agents. They ask for tests and not
  for rules, because rules take an agent longer: add those where a mistake costs much.
- **`dotelm new tank --template control_example`** makes a control program instead, whose instructions do ask for rules
  ([control.md](control.md)).
- **`dotelm run`** builds the program when it has changed, and runs it. What follows `--` are the program's arguments.
- **`dotelm run --watch`** starts it again whenever its code changes. A version with errors leaves the one before
  running.

The rest of this page builds a project by hand, to show what each part is.

## A project

A dotelm project is an Elm project:

| Place | What is in it |
| --- | --- |
| `elm.json` | the packages that it uses |
| `src/` | your modules |
| `checks/` | rules between several functions |
| `tests/` | tests |

```json
{
    "type": "application",
    "source-directories": [ "src", "checks" ],
    "elm-version": "0.19.1",
    "dependencies": {
        "direct": { "elm/core": "1.0.5" },
        "indirect": {}
    },
    "test-dependencies": { "direct": {}, "indirect": {} }
}
```

`src/Stock.elm` takes items off a shelf. These words say what must hold, and none changes what the program does:

- `requires` says what callers must pass.
- `ensures` says what is true of every result. `returns` gives names to its parts; without it, the whole is `result`.

```elm
module Stock exposing (take)


take : Int -> Int -> ( Int, Int )
take wanted onShelf =
    requires wanted >= 0 && onShelf >= 0
    returns ( taken, left )
    ensures taken + left == onShelf
    if wanted >= onShelf then
        ( onShelf, 0 )

    else
        ( wanted, onShelf - wanted )
```

A check is an exposed function in `checks/` that returns `Bool`. It must be `True` for every argument.

```elm
module StockChecks exposing (neverTakesMoreThanWanted)

import Stock


neverTakesMoreThanWanted : Int -> Int -> Bool
neverTakesMoreThanWanted wanted onShelf =
    if wanted >= 0 && onShelf >= 0 then
        let
            ( taken, _ ) =
                Stock.take wanted onShelf
        in
        taken <= wanted

    else
        True
```

## Settings

A program that needs settings, such as an address, says which. Its `main` takes a record of them:

```elm
type alias Settings =
    { address : String
    , tcpPort : Int
    , note : Maybe String
    }


main : Settings -> Task String ()
main settings =
    ...
```

`dotelm run` reads them once, before anything of the program runs, from `settings.json` beside `elm.json`:

```json
{ "address": "192.168.1.10", "tcpPort": 502 }
```

- **An environment variable wins over the file.** Its name is that of the setting in capitals, after `SETTING_`:
  `SETTING_TCP_PORT=1502`. Use one for a password, and keep that out of the file.
- **A setting is an `Int`, `Float`, `Bool` or `String`,** or a `Maybe` of one when it may be left out.
- **Wrong settings stop the program at once,** with exit code 2 and a message for each that is missing, misspelled or of
  another kind. No message shows a value.
- **A change counts from the next start,** also with `--watch`.

Another .NET host gives them as the service `DotElm.Start.ISettings`.

## Check it

```bash
dotelm check --project . --watch
```

This answers now and again whenever you save: the types, the rules and the tests together.

```text
OK: 3 rules proved.
src/Stock.elm:9:8: no rule or test notices if `wanted >= onShelf` becomes `(wanted >= onShelf) && False`.
The program is not wrong for that, but nothing says what must be true there. If it matters, write
that down as a rule or test: what must hold, and not what the code does now.
```

A rule that is proved holds for every 64-bit `Int`, overflow included. The last lines come from changing the program in
small ways and checking each version. Here, taking 5 from a shelf of 3 could leave -2 and nothing said that cannot
happen. Add the promise:

```elm
    ensures taken + left == onShelf
    ensures left >= 0
```

Now it finds nothing more, and that is no proof that nothing is missing. It tries small changes only, and a `take` that
always gives `( 0, onShelf )` still keeps every rule. So ask yourself what the function is for: to take what is wanted,
or all there is when that is less.

```elm
    ensures taken + left == onShelf
    ensures left >= 0
    ensures taken == min wanted onShelf
```

Take a missing rule from what the program is for, not from the code. A rule that repeats the code is true whatever the
code does, and so says nothing.

What it does again, and what not:

- **It does only what a change can touch,** also when you start it again. What it proved and tested is kept in `obj/`.
- **When nothing changed** since the last good answer, it gives that answer again at once.
- **It tries small changes** where the code is new or where something was missing. `dotelm check --project . --all`
  tries them in the whole program, for example after you removed a rule.
- **To begin from nothing,** delete `obj/`.

A mistake such as `( wanted, onShelf - wanted + 1 )` is told with values that show it in compiled code:

```text
src/Stock.elm:8:5: this rule is broken
    fails: returned False in compiled code; arguments 0 1; ...
```

Without `--watch` it answers once, and exits with 1 when something is wrong. A rule that is only tested, because no
proof was found, is told and stops only a release.

### The checker that stays

The first check without `--watch` leaves a checker running in the background, and the next ones ask it:

| Size of the program | A check after a change, without it | With it |
| --- | --- | --- |
| 100 lines | 3.5 s | less than 0.1 s |
| 100,000 lines | 17 to 28 s | about 0.13 s |

These are times of 29 December 2026 on an Intel i5-10310U.

- **The command ends** as soon as it is known whether the program is right, also when asked again during a search. A later check tells what the search found once it has finished.
- **The checker stops** when nobody has asked for ten minutes, or when `obj/` or the whole project is deleted.
- **It takes about 350 MB,** and up to 2.6 GB for a moment while it looks for missing rules in 100,000 lines.
- **With `--alone`** one command does everything and nothing stays, as you may want on a build server.
- **On Windows** no checker stays yet.

### How much of the computer it takes

Nothing has to be set. Two environment variables change what `dotelm` takes:

| Variable | Without it | With it |
| --- | --- | --- |
| `DOTELM_THREADS=4` | The compiler has a thread on each core, and one test program runs for each two processors | At most this many work at the same time |
| `DOTELM_MEMORY=4000` | The compiler may use three quarters of the memory that is free, or that the container has left | It may use this many MB, which can be more or less |

- **More memory makes nothing faster.** The compiler takes only what the program needs. Set it higher for a very large
  program that was stopped, and lower to keep a shared computer free.
- **When the compiler needs more than it may use,** it stops and says so. Other programs are never stopped for it.
- **The rest of `dotelm`** is a .NET program and is not in this number. Each program that runs tests has a limit of its
  own.
- **A checker that stays** keeps what was set when it started.

### Its parts

| Command | For | Read |
| --- | --- | --- |
| `dotelm prove` | the rules alone, each with its answer | [checks.md](checks.md) |
| `dotelm test` | the tests alone, or one of them | [test.md](test.md) |
| `dotelm mutate` | more of the small changes | [mutate.md](mutate.md) |
| the `check` tool | the same answer, for a coding agent | [inspect.md](inspect.md) |

[codes.md](codes.md) lists every code.

## Build

```bash
dotelm format --project .
dotelm build --project . --out out/Stock.dll
```

`format` lays out `src/`, `checks/` and `tests/` in the one standard layout. `build` makes a .NET assembly that C# or F#
calls ([dotnet.md](dotnet.md)). Its options change that:

| Option | What it does |
| --- | --- |
| `--name Stock` | names the assembly |
| `--as exe` | makes a program that runs by itself ([targets.md](targets.md)) |
| `--target c` | makes one without any .NET ([targets.md](targets.md)) |
| `--release` | refuses to build until every condition and check is proved, or listed with a reason in `release-exceptions.json` ([checks.md](checks.md#release-builds)) |
| `--timings` | tells how long each step took. Every command has it. The steps are .NET activities of the source `DotElm`, so other tools can listen to them too |

## Next

- [programs.md](programs.md): a whole program with input, files and tests. New projects have it too.
- [language.md](language.md): what Elm source is accepted, and what conditions may say.
- [deriving.md](deriving.md): code written for your types, such as reading and writing them as JSON.
- [editor.md](editor.md): answers while you type, in an editor or a coding agent.
- [boundary.md](boundary.md): calling .NET libraries from Elm.
