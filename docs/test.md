# Elm tests

`dotelm test --project DIR` runs tests written for
[elm-explorations/test](https://package.elm-lang.org/packages/elm-explorations/test/1.2.1/), version 1.2.1. The project lists
it under `test-dependencies`, which `dotelm new` and `dotelm install elm-explorations/test` do. Put the tests in `tests/`, and expose each suite:

```elm
module PriceTest exposing (suite)

import Expect
import Fuzz
import Price
import Test exposing (Test, describe, fuzz, test)


suite : Test
suite =
    describe "discounted"
        [ test "takes a quarter off" (\_ -> Price.discounted 25 200 |> Expect.equal 150)
        , fuzz Fuzz.int "never costs less than nothing" (\percent -> Price.discounted percent 100 |> Expect.atLeast 0)
        ]
```

```text
tests/PriceTest.elm:11:5: V002: failed: PriceTest.suite/discounted/never%20costs%20less%20than%20nothing
    -1
    ╵
    │ Expect.atLeast
    ╷
    0
    with 101
    shrinking completed after 1257 steps

2 tests: 1 passed, 1 failed
Run one test again with --test and its name.
```

The command exits 0 when everything passed, 1 when anything did not, and 2 when there was nothing to run or an option was
wrong. Passed tests are only counted. `--format json` gives every result, with its code from [codes.md](codes.md).

| Answer | Meaning |
| --- | --- |
| passed | the test ran and its expectation held |
| passed on samples | a fuzz test held for every value tried; this is not a proof ([checks.md](checks.md) has those) |
| failed | the expectation did not hold; for a fuzz test, with the smallest failing value found |
| crashed | the program stopped with a fault, such as an overflow or `Debug.todo` |
| timeout | the test worked for more than 5 seconds, or took over 256 MB or 16 KB of printed text; time spent waiting for a busy computer is not counted |
| not-run, skipped | a `todo`, a `skip`, or left out by `only`; these also exit 1 |
| missing, changed | a snapshot has no approved file, or differs from it |
| invalid-suite | an empty suite, two tests with one name, or a test that no exposed suite uses, so it never runs |

A test that crashes or never ends does not stop the others: tests run in a separate process, which is replaced.

## Fuzz tests

Each fuzz test tries 100 values. `--count N` changes that, unless the test uses `fuzzWith`. `--seed N` picks other values;
the default is 0, so two runs give the same answers. A test's values depend on the seed and its name, not on which other
tests run. A failure is run again in a new process, and is reported as `inconsistent` if it does not fail the same way.

Generating values may take 2 seconds and shrinking another 2, or 100,000 steps. When shrinking stops early the failure is
still reported, and says that a smaller failing value may exist.

## Tests of tasks

A `Task` can be tested in a simulated computer, with `dotelm install dotelm/simulate`. Its clock skips the waiting, and its
disk is empty at first. The test runs 200 times, each time with another number, the seed. The seed decides which of the
things that are ready goes first, and when the power goes off:

```elm
module OrdersTest exposing (suite)

import Orders
import Simulate
import Task exposing (Task)
import Test exposing (Test)


suite : Test
suite =
    Simulate.test "a confirmed order survives a power cut" <| do
        confirmed <- Simulate.powerCutDuring [ save "tea", save "coffee" ]
        saved <- Orders.all
        Simulate.check "nothing confirmed is lost"
            (List.all (\name -> List.member name saved) confirmed)


save : String -> Task String String
save name =
    Orders.add name |> Task.map (\_ -> name)
```

The test fails when the task fails for one seed. Here `Orders.add` wrote only the new order and forgot the others:

```text
    nothing confirmed is lost

    Seed 1. What happened:

        make a temporary file
        write to a temporary file
        flush a temporary file
        rename a temporary file to orders
        flush the folder of the program
        make a temporary file
        write to a temporary file
        flush a temporary file
        rename a temporary file to orders
        flush the folder of the program
        the power goes off
        the computer starts again
```

The seeds are always the same 200, so the test gives the same answer each time. Files from `FileSystem` are simulated. A task
that needs something else, such as the network, can't be tested this way yet.

## Snapshots

A snapshot compares text that a test makes, such as a rendered page, with a file that you approved:

```elm
import DotElm.Snapshot as Snapshot

suite =
    test "receipt" (\_ -> Snapshot.text "two items" (Receipt.render order))
```

The first run says that nothing is approved. `dotelm approve --project DIR` runs the tests and writes the text to
`tests/snapshots/`, in a folder named after the test. Add `--test NAME` to approve one test. Nothing else writes these files,
so commit them and review their changes in git. When the text changes, the test fails and shows the lines that differ:

```text
tests/Spec.elm:6:9: V008: changed: Spec.suite/receipt
    The snapshot changed. Run dotelm approve --project . --test Spec.suite/receipt if this is right.
    tests/snapshots/Spec.suite/receipt/two%20items.txt
     Tea 3
    -Total 5
    +Total 6
```

Every character counts, spaces and line endings included; if git changes line endings, mark the folder `-text` in
`.gitattributes`. For a value that is not text, use `Debug.toString`. A test that failed for another reason has nothing to
approve. Files that no test uses any more are listed, and kept until you delete them. One test may record 1 MiB.

## One test

`--test NAME` runs one suite or one test, by the name shown in the report, such as `PriceTest.suite/discounted`
followed by `/takes%20a%20quarter%20off`.

## Releases and mutation

`dotelm build --release` runs the tests with the default seed and count, and builds only when every one passed.
[`dotelm mutate`](mutate.md) runs them on each change that the conditions let through, so it also shows what your tests miss.

The MCP server offers the `test` tool, with `test`, `count` and `seed`. It has no tool for approving snapshots.

## Not yet

- `Test.Html`. Importing it is an error that says so.
