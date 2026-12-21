# Getting started

This walks through one small Elm module: stating what it promises, proving it, finding a promise that is missing, and
building it for .NET.

## Set up

dotelm is built from this repository. You need the .NET SDK named in `global.json` (10.0.403 or a later 10.0 feature
release).

```bash
dotnet build src/DotElm.Cli -c Release
scripts/restore-z3.sh
scripts/restore-elm-format.sh
```

The command is then `src/DotElm.Cli/bin/Release/net10.0/dotelm`; put that folder on your `PATH` to call it `dotelm`. The
two scripts download the pinned z3 prover and elm-format, checking their SHA-256 sums.

**Open:** there is no packaged release or installer yet.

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

## Prove it

```bash
dotelm prove --project .
```

Each condition and check gets one answer. Here all three are `Q001: ... proved`, for every 64-bit `Int`, overflow
included. A mistake such as `( wanted, onShelf - wanted + 1 )` gets two `Q002: ... fails` answers, each with arguments
that show it in compiled code: the `ensures` gives `returned False in compiled code; arguments 0 1`, and the check finds
`F001: 9223372036854775807 + 1`, an overflow at the largest `Int`. [codes.md](codes.md) lists every answer, and
[checks.md](checks.md) says what each one rests on.

## Find what your conditions miss

A proof only covers what the conditions say. `mutate` changes the code one small step at a time and proves each changed
version:

```bash
dotelm mutate --project . --count 20
```

For `Stock` it reports, among changes it caught:

```text
src/Stock.elm:8:8: comparison: `(wanted >= onShelf)` -> `(wanted == onShelf)`: conditions too weak: changed behavior passed every checked condition and test
```

Taking 5 from a shelf of 3 would then leave -2, and nothing said that cannot happen. Add the promise:

```elm
    ensures Tuple.first result + Tuple.second result == onShelf
    ensures Tuple.second result >= 0
```

Now every change `mutate` makes is caught or is equivalent to the original. [mutate.md](mutate.md) explains the answers.

## Build

```bash
dotelm format --project .
dotelm build --project . --out out/Stock.dll
```

`format` lays out `src/`, `checks/` and `tests/` with the pinned elm-format. `build` makes a .NET assembly that C# or F#
calls ([dotnet.md](dotnet.md)); `--main Main.main` makes a program instead. `--release` refuses to build until every
condition and check is proved, or listed with a reason in `release-exceptions.json` ([checks.md](checks.md#release-builds)).

## Next

- [language.md](language.md): what Elm source is accepted, and what conditions may say.
- [editor.md](editor.md): answers while you type, in an editor or a coding agent.
- [boundary.md](boundary.md): reaching .NET from Elm.
