# How fast compiled programs run

Repeat with `DOTNET_TieredCompilation=0 dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll programs`
after a Release build, with nothing else running. The programs are written in Elm
([Programs.elm](../tests/DotElm.Speed/Programs.elm)) and compiled by the real compiler. The first five are beside the same
algorithms in C# by hand, the rest beside what a C# programmer has for the job: .NET's immutable collections, `List` and LINQ.
Median of 20 runs in milliseconds, 22 December 2026, Intel i5-10310U, .NET 10.0.

| Program | Elm | C# by hand | Ratio |
| --- | --- | --- | --- |
| Arithmetic, 1,000,000 steps | 3.1 | 1.7 | 1.85 |
| 1,000,000 messages to a 12-field record, on 25 December | 9.6 | 24.0 | 0.40 |
| Map, filter and fold 1,000,000 items, own list type | 311 | 290 | 1.07 |
| The same with elm/core's `List` | 2.6 | 302 | 0.01 |
| AVL tree, 100,000 inserts and lookups | 85 | none written | |
| `Dict` of 100,000 numbers: insert, update, get, fold | 226 | 164 | 1.38 |
| `Dict` of 30,000 strings: insert, get | 56 | 50 | 1.13 |
| `Set` of 50,000: build, intersect, union | 205 | 165 | 1.24 |
| `Array` of 100,000: push, set, get, map | 105 | 183 | 0.57 |
| Change one of 200 records in a list and count some, 5,000 times | 27 | 8.4 | 3.2 |
| Join, split, parse and filter 20,000 lines of text | 23 | 9.5 | 2.4 |

The record list is what many programs do for each message. An Elm list is an object for each item, where C#'s `List` is one
array, and that is most of the difference: 65 MB is allocated against 10 MB. It took 52 ms until `map`, `filter`, `foldl`,
`foldr`, `length` and `reverse` got loops of their own in compiled code. They call the function for the items in elm/core's
order.

The ratios below 1 do not mean that Elm is faster than C# in general. C# that changes its data in place, with arrays,
`Dictionary` and `HashSet`, does the same jobs much faster. On 25 December 2026, in milliseconds:

| Program | Elm | C# that changes in place | Elm takes |
| --- | ---: | ---: | ---: |
| Arithmetic | 3.4 | 2.3 | 1.4 times as long |
| Record update | 9.6 | 3.0 | 3 times |
| Own list | 329 | 3.8 | 87 times |
| Core `List` | 2.6 | 4.0 | 0.6 times |
| `Dict` | 226 | 5.6 | 41 times |
| `Dict` with strings | 53 | 3.5 | 15 times |
| `Set` | 202 | 7.1 | 28 times |
| `Array` | 104 | 1.0 | 107 times |
| List of records | 30 | 3.0 | 10 times |
| Text | 21 | 6.2 | 3 times |

The core `List` program is `List.range`, `map`, `filter` and `foldl` in a row. Compiled code makes one loop of them and
no list, so 40 bytes are allocated where there were 96 MB. This holds for `map` and `filter` that end in `foldl`, `sum`,
`product` or `length`, written with `|>` or with a name for a list that is used once. A list that is used twice is made
once, as written. With `Debug.log` in such functions, each item goes through all of them before the next one starts.

`{ model | count = 1 }` writes into the old record when nothing else can still see it, as in a loop that only passes the
newest one on. That took the record program from 24 ms to 14. A record that a list, another value or a function value may
still hold is copied, and so is one that comes from a .NET function.

A list or a constructor whose parts are all written in the code, as `Add 5` or `[ 1, 2, 3 ]`, is made the first time and
then used again. That took the record program from 14 ms to 9.6, as each of its messages was made anew before.

`Dictionary` and `HashSet` keep no order, as `Dict` and `Set` do, but these jobs do not need it. The array program
changes one item 100,000 times, which costs a copy of a small part each time in Elm and nothing in C#.

Two more runs on 25 December 2026
gave the same picture: 0.55 to 3.5 times, with 3.3 and 3.5 for the record list.

Both arithmetic times move between runs: Elm's has been 2.45 to 3.1 and C#'s 1.7 or 2.2. Elm's costs more than .NET's own
checked instructions because an overflow fault says where it happened and with which numbers. When the second number is written in the code, as in
`n - 1`, the check is a single comparison.

Items are put in an array to begin with the last, so mapping 1,000,000 numbers allocates 96 MB where the C# version, which
copies the list, allocates 160 MB. The same is done wherever a program says `List.foldl f start (List.reverse items)`.

To read a text one place at a time, write `List.head (String.toList (String.dropLeft place text))`, on one line or with
`|>`. Compiled code looks at that place and copies nothing: a scan of 20,000 characters takes 19 ms, where copying the rest
of the text at every place took 3 seconds. Places count as in `String.length`, so step over a character beyond `0xFFFF`
by two. Keep the three calls together: with a `let` between them the text is copied. `List.length (String.toList text)`,
the number of characters, makes no list either.

A small function that is given a function costs no call and makes no function value: `step |> andThen (\value -> ...)`,
`Maybe.map` and `Result.andThen` run as the `case` you would write by hand. This holds for a function that doesn't call
itself, has at most 40 parts, and calls the function it is given in one place. A parser written with its own `andThen`
got 22% faster by it, on 25 December 2026.

Comparing with a constructor that holds nothing, as in `state == Closed`, and with an empty list creates nothing.

The trial's tree took 66 ms: it had one class with nulls for empty trees, where a real custom type has a case for each and a
tag (120 MB allocated against 105 MB).

All 100,000 lines of the generated workload, every definition included, take 0.70 s to become core and 2.57 s to become one
assembly of 8.0 MB, of which 0.5 MB is the embedded debugging information that lets faults and debuggers name Elm lines.
A running compiler keeps that core and the module assemblies it has made, so after an edit inside one module only that
module is compiled again and the new version is running within 100 ms. On 21 December 2026 the median of several runs was
45 ms, checking included, on the same machine.
