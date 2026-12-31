# How fast compiled programs run

Ten small programs, each compared with C# twice: with data that never changes, as in Elm, and with data that is changed
in place.

- **The programs** are written in Elm ([Programs.elm](../tests/DotElm.Speed/Programs.elm)) and compiled as by
  `dotelm build`.
- **The times** are milliseconds, the median of 20 runs, on 26 December 2026 with an Intel i5-10310U and .NET 10.0.
- **To repeat it,** make a Release build and run this with nothing else running:

  ```bash
  DOTNET_TieredCompilation=0 dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll programs
  ```

## Release speed checks

```bash
dotnet build tests/DotElm.Speed -c Release
DOTNET_TieredCompilation=0 dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll steady
```

`steady` takes about a minute once the compiler has been built. It prints a Markdown table, and exits with 1 when a limit
is passed. The release workflow shows the table on the page of its run, and then publishes nothing.

| Check | Limit |
| --- | --- |
| Memory made by each Elm program | 10% and 1 KB more than now |
| Elm beside C# that changes data in place | 1.5 times the highest ratio of the computers that were tried |
| Memory made for a quick web request, and held for each of 2,000 that wait | 10% more than now |
| The slowest quick answer beside a fault each second | 5 times the slowest without it |
| The slowest quick answer beside one slow page after another | 8 times the slowest without it |

- **Memory is the sharp check.** It is counted, and the same on every computer.
- **The ratio to C# is a coarse one.** It differs between processors, for one program from 5 to 69. So it finds only what
  gets several times slower.
- **The web server** has a process of its own and two processors. Of three rounds of each kind, the best one counts.
- **Times in milliseconds,** and what endless recursion does to other requests, are shown and have no limit.

## Beside C# with data that never changes

The first five are beside the same algorithms in C# by hand. The rest are beside what a C# programmer has for the job:
.NET's immutable collections, `List` and LINQ.

| Program | Elm | C# by hand | Ratio |
| --- | --- | --- | --- |
| Arithmetic, 1,000,000 steps | 3.3 | 2.3 | 1.44 |
| 1,000,000 messages to a 12-field record | 10.6 | 23.1 | 0.46 |
| Map, filter and fold 1,000,000 items, own list type | 182 | 313 | 0.58 |
| The same with elm/core's `List` | 2.5 | 309 | 0.01 |
| AVL tree, 100,000 inserts and lookups | 69 | none written | |
| `Dict` of 100,000 numbers: insert, update, get, fold | 99 | 181 | 0.55 |
| `Dict` of 30,000 strings: insert, get | 41 | 48 | 0.86 |
| `Set` of 50,000: build, intersect, union | 148 | 173 | 0.86 |
| `Array` of 100,000: push, set, get, map | 21 | 200 | 0.11 |
| Change one of 200 records in a list and count some, 5,000 times | 26 | 8.9 | 3.0 |
| Join, split, parse and filter 20,000 lines of text | 18 | 11.8 | 1.5 |

Where Elm is slower:

- **The list of records** is what many programs do for each message. An Elm list is an object for each item, where C#'s
  `List` is one array, and that is most of the difference: 65 MB is allocated against 10 MB.
- **Arithmetic** costs more than .NET's own checked instructions, because an overflow says where it happened and with
  which numbers. When the second number is written in the code, as in `n - 1`, the check is a single comparison. Both
  times move between runs: Elm's from 2.45 to 3.4, and C#'s 1.7 or 2.3.

## Beside C# that changes its data in place

The ratios below 1 do not mean that Elm is faster than C# in general. C# that changes its data in place, with arrays,
`Dictionary` and `HashSet`, does the same jobs much faster:

| Program | Elm | C# that changes in place | Elm takes |
| --- | ---: | ---: | ---: |
| Arithmetic | 3.3 | 1.8 | 1.8 times as long |
| Record update | 10.6 | 3.0 | 3.5 times |
| Own list | 182 | 3.9 | 47 times |
| Core `List` | 2.5 | 4.0 | 0.6 times |
| `Dict` | 99 | 5.6 | 18 times |
| `Dict` with strings | 41 | 3.6 | 12 times |
| `Set` | 148 | 7.2 | 20 times |
| `Array` | 21 | 1.0 | 21 times |
| List of records | 26 | 3.0 | 9 times |
| Text | 18 | 5.5 | 3 times |

`Dictionary` and `HashSet` keep no order, as `Dict` and `Set` do, but these jobs do not need it. About half of the
`Array` time is `Array.set` at scattered places, each of which is found through three or four blocks.

## Values that are changed in place

A finished program, which `dotelm build` and `dotelm run` make, changes a value where it is when nobody else can see it.
This holds for records, custom types, `Dict`, `Set` and `Array`, and it needs nothing from you: a program gives the same
answers either way. On 26 December 2026 it changed these times, in milliseconds, and the memory that is allocated:

| Program | Copying | In place | Memory |
| --- | ---: | ---: | --- |
| `Dict` of numbers | 216 | 99 | 183 to 19 MB |
| `Dict` of strings | 57 | 41 | 41 to 11 MB |
| `Set` | 213 | 148 | 326 to 37 MB |
| `Array` | 84 | 21 | 147 to 27 MB |
| AVL tree | 89 | 69 | 120 to 13 MB |
| Own list | 320 | 182 | 160 to 80 MB |
| Record update | 9.5 | 10.6 | none |
| List of records | 22 | 26 | 41 MB as before |

Each value has a mark for "somebody else may have this too", and a value with a mark is copied. These set it:

- a second name for the value
- a place in another value
- a function value that uses it

So the first change after you keep an old version costs a copy of the way to it, and the changes after that cost none.
`{ model | items = Array.set 0 1 model.items }` changes the array in place too. Items of a `List` are always copied, as
a list has no mark.

How much old versions cost depends on how often you keep one. This is the time of one change at a scattered place of an
array of 100,000 numbers, when the program keeps the last ten versions that it saved. C# has one array that it writes
into, and copies the whole array to save a version.

| A version is kept | Elm `Array.set` | C# array |
|---|---|---|
| Never | 65 to 70 ns | 1.6 ns |
| After every 1,000 changes | 77 ns | 110 ns |
| After every 100 changes | 81 ns | 1,014 ns |
| After every 10 changes | 94 ns | 9,310 ns |

`FlatArray` has its items in one block. A change copies the whole block when an old version is kept, as in C#, so
`Array` is the better one for that. When none is kept, these are the times to find the primes up to 2,000,000:

| `FlatArray` | `Array` | An array in C# |
| --- | --- | --- |
| about 50 ms | 530 ms | 22 ms |

## What the compiler does by itself

Nothing has to be written in a special way for these. They hold for a finished program, which `dotelm build` and
`dotelm run` make. Tests, checks and `dotelm check` run the program as it is written, which copies.

| What you write | What the program does |
| --- | --- |
| `map` and `filter` that end in `foldl`, `sum`, `product` or `length` | one loop and no list between them: 40 bytes instead of 96 MB in the core `List` program |
| `List.foldl f start (List.reverse items)` | goes through the items from the last, and makes no second list |
| `Array.map` over 1,000,000 numbers | puts the items in from the last: 96 MB, where the C# version, which copies the list, allocates 160 |
| `type Id = Id Int`, one case with one value | has the number itself, and no object |
| `Add 5` or `[ 1, 2, 3 ]`, with all parts written in the code | is made once and used again |
| `state == Closed`, or a comparison with `[]` | makes nothing |
| `step \|> andThen (\value -> ...)`, `Maybe.map`, `Result.andThen` | runs as the `case` you would write by hand |
| `List.length (String.toList text)` | counts the characters, and makes no list |
| A helper for "any record with `counts`", with or without a type annotation | has a version for each record it is used with, which changes the array in place too |

When each holds:

- **One loop** needs the functions to be joined with `|>`, or with a name for a list that is used once. A list that is
  used twice is made once, as written. With `Debug.log` in such functions, each item goes through all of them before the
  next one starts.
- **A type with one value** stays an object where .NET code or `Debug.toString` can see it, and in a type that has
  itself inside.
- **A small function that is given a function** costs no call when it doesn't call itself, has at most 40 parts, and
  calls the function it is given in one place. A parser written with its own `andThen` got 22% faster by it, on 25
  December 2026.

## What you can do

- **To read a text one place at a time,** write `List.head (String.toList (String.dropLeft place text))`, on one line or
  with `|>`. Compiled code looks at that place and copies nothing: a scan of 20,000 characters takes 19 ms, where
  copying the rest of the text at every place took 3 seconds.
  - Keep the three calls together. With a `let` between them the text is copied.
  - Places count as in `String.length`, so step over a character beyond `0xFFFF` by two.
- **For many changes one after another,** use `FlatArray` when no old version is kept, and `Array` when some are.

How long `dotelm check` takes after an edit is in [getting-started.md](getting-started.md#the-checker-that-stays).
