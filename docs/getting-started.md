# Getting started

This walks through one small Elm module: stating what it promises, checking it, finding a promise that is missing, and
building it for .NET.

## Set up

dotelm runs on 64-bit Linux with .NET 10 or 11. Install .NET first: the SDK, or at least its ASP.NET Core runtime.

Then make the package from this repository and unpack it, in one step:

```bash
scripts/install.sh
```

This puts the command in `~/.local/bin` and everything else in `~/.local/share/dotelm`. To install somewhere else, give the
folder: `scripts/install.sh /opt/dotelm`. Making the package needs the SDK named in `global.json` and gcc or clang, takes
a few minutes, and downloads the pinned z3 prover, checking its SHA-256 sum. Run it again after an update of the repository.

`scripts/package.sh` only makes the package, `artifacts/dotelm-linux-x64.tar.gz`. It holds one folder with the compiler, the
prover and the libraries. On another computer nothing is built: unpack it anywhere, also where only an administrator can
write, and put a link to `dotelm/dotelm` on the PATH.

```bash
tar -xzf dotelm-linux-x64.tar.gz -C ~/.local/share
ln -s ~/.local/share/dotelm/dotelm ~/.local/bin/dotelm
```

`dotelm --version` tells which one you have, and from which commit. `dotelm upgrade --from dotelm-linux-x64.tar.gz` puts a
newer package in its place: it unpacks the new one and tries it first, so the old one stays when something is wrong.
Without `--from` it downloads the newest release.

The computer needs a C library (glibc) at least as new as where the package was made, so an old system may refuse it.

| To do this | You also need |
| --- | --- |
| Check, prove, test and run Elm | Nothing |
| Build F# or C# code of your own | The .NET SDK |
| Make a program that runs without .NET installed: `dotelm build --as exe` | The .NET SDK; with `--aot` gcc or clang too |
| Make one without any .NET: `dotelm build --target c` | gcc or clang |

`dotelm` uses the .NET that `DOTNET_ROOT` names, or else the first one on the PATH or in the usual folders that has version
10 or 11. Where it has both, it runs on 10.

**Open:** there is no release to download yet, and other systems are not tested.

## Start

```bash
dotelm new shop
cd shop
dotelm run --project . -- 4200
dotelm test --project .
```

`new` makes a small program with two tests and instructions for coding agents. The instructions ask for tests and not for
rules, because rules take an agent longer: add them where a mistake costs much. Those of a control program do ask for rules. `run` builds it when it has
changed and runs it; what follows `--` are the program's arguments. With `--watch` the program starts again whenever its code
changes, and a version with errors leaves the one before running. `dotelm new tank --control` makes a control program instead
([control.md](control.md)).

The rest of this page builds a project by hand, to show what each part is.

## A project

A dotelm project is an Elm project: `elm.json`, your modules in `src/`, and properties in `checks/`.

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

`src/Stock.elm` takes items off a shelf. `requires` says what callers must pass; `ensures` says what every result
satisfies, and names the result `result`. Neither changes what the program does.

```elm
module Stock exposing (take)


take : Int -> Int -> ( Int, Int )
take wanted onShelf =
    requires wanted >= 0 && onShelf >= 0
    ensures Tuple.first result + Tuple.second result == onShelf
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
    wanted < 0 || onShelf < 0 || Tuple.first (Stock.take wanted onShelf) <= wanted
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
src/Stock.elm:8:8: no rule or test notices if `(wanted >= onShelf)` becomes `((wanted >= onShelf) && False)`.
src/Stock.elm:8:8: no rule or test notices if `(wanted >= onShelf)` becomes `(wanted == onShelf)`.
The program is not wrong for that, but nothing says what must be true there. If it matters, write
that down as a rule or test: what must hold, and not what the code does now.
```

A rule that is proved holds for every 64-bit `Int`, overflow included. The last lines come from changing the program in
small ways and checking each version. Here, taking 5 from a shelf of 3 could leave -2 and nothing said that cannot
happen. Add the promise:

```elm
    ensures Tuple.first result + Tuple.second result == onShelf
    ensures Tuple.second result >= 0
```

Take a missing rule from what the program is for, not from the code. A rule that repeats the code is true whatever the
code does, and so says nothing.

The check remembers in `obj/` what it proved and tested, and does only what a change can touch, also when you start it
again. When nothing changed since the last good answer, it gives that answer again at once. Changes are tried where the
code is new or where something was missing. To try them in the whole program, for example after removing a rule, use
`dotelm check --project . --all`. To begin from nothing, delete `obj/`.

A mistake such as `( wanted, onShelf - wanted + 1 )` is told with values that show it in compiled code:

```text
src/Stock.elm:7:5: this rule is broken
    fails: returned False in compiled code; arguments 0 1; ...
```

Without `--watch` it answers once, and exits with 1 when something is wrong. A rule that is only tested, because no proof
was found, is told and stops only a release.

The first such check leaves a checker running in the background, and the next ones ask it. In a program of 100 lines the
answer after a change takes less than 0.1 seconds in place of 3.5, and in one of 100,000 lines about 0.13 in place of 17
to 28 (29 December 2026, Intel i5-10310U). The command ends as soon as it is known whether the program is right. The checker then looks for missing rules, and the next check
tells what it found. It stops when nobody has asked for ten minutes, or when `obj/` or the whole project is deleted. It
takes about 350 MB, and up to 2.6 GB for a moment while it looks for missing rules in 100,000 lines. With `--alone` one
command does everything and nothing stays, as you may want on a build server. On Windows no checker stays yet.

The parts are commands of their own when you need their options: `prove` ([checks.md](checks.md)), `test`
([test.md](test.md)) and `mutate` ([mutate.md](mutate.md)). [codes.md](codes.md) lists every code. A coding agent gets the
same answer from the `check` tool ([inspect.md](inspect.md)).

## Build

```bash
dotelm format --project .
dotelm build --project . --out out/Stock.dll
```

`format` lays out `src/`, `checks/` and `tests/` in the one standard layout. `build` makes a .NET assembly that C# or F#
calls ([dotnet.md](dotnet.md)); `--name Stock` names it. With `--as exe` you get a program that runs by
itself, and with `--target c` one without any .NET; [targets.md](targets.md) compares them. `--release` refuses to build until every
condition and check is proved, or listed with a reason in `release-exceptions.json` ([checks.md](checks.md#release-builds)).

Add `--timings` to any command to see how long each step took. The steps are .NET activities of the source `DotElm`, so
other tools can listen to them too.

## Next

- [programs.md](programs.md): a whole program with input, files and tests. New projects have it too.
- [language.md](language.md): what Elm source is accepted, and what conditions may say.
- [editor.md](editor.md): answers while you type, in an editor or a coding agent.
- [boundary.md](boundary.md): calling .NET libraries from Elm.
