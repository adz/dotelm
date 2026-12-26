# How fast compiled programs run

Repeat with `DOTNET_TieredCompilation=0 dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll programs`
after a Release build, with nothing else running. The programs are written in Elm
([Programs.elm](../tests/DotElm.Speed/Programs.elm)) and compiled by the real compiler. The first five are beside the same
algorithms in C# by hand, the rest beside what a C# programmer has for the job: .NET's immutable collections, `List` and LINQ.
Median of 20 runs in milliseconds, 26 December 2026, Intel i5-10310U, .NET 10.0. Elm is compiled as by `dotelm build`.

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

The record list is what many programs do for each message. An Elm list is an object for each item, where C#'s `List` is one
array, and that is most of the difference: 65 MB is allocated against 10 MB. It took 52 ms until `map`, `filter`, `foldl`,
`foldr`, `length` and `reverse` got loops of their own in compiled code. They call the function for the items in elm/core's
order.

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

The core `List` program is `List.range`, `map`, `filter` and `foldl` in a row. Compiled code makes one loop of them and
no list, so 40 bytes are allocated where there were 96 MB. This holds for `map` and `filter` that end in `foldl`, `sum`,
`product` or `length`, written with `|>` or with a name for a list that is used once. A list that is used twice is made
once, as written. With `Debug.log` in such functions, each item goes through all of them before the next one starts.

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

Each value has a mark for "somebody else may have this too". A second name for it, a place in another value, or a
function value that uses it sets the mark, and a value with a mark is copied. So the first change after you keep an old version
costs a copy of the way to it, and the changes after that cost none. `{ model | items = Array.set 0 1 model.items }`
changes the array in place too. Items of a `List` are always copied, as a list has no mark.

How much old versions cost depends on how often you keep one. This is the time of one change at a scattered place of an
array of 100,000 numbers, when the program keeps the last ten versions that it saved. C# has one array that it writes
into, and copies the whole array to save a version.

| A version is kept | Elm `Array.set` | C# array |
|---|---|---|
| Never | 65 to 70 ns | 1.6 ns |
| After every 1,000 changes | 77 ns | 110 ns |
| After every 100 changes | 81 ns | 1,014 ns |
| After every 10 changes | 94 ns | 9,310 ns |

`FlatArray` has its items in one block. Finding the primes up to 2,000,000 takes about 50 ms with it, 530 with `Array` and
22 with an array in C#. A change copies the whole block when an old version is kept, as in C#, so `Array` is the
better one for that.

A type with one case that has one value, such as `type Id = Id Int`, costs nothing: a finished program has the number
itself. It stays an object where .NET code or `Debug.toString` can see it, and in a type that has itself inside.

It makes no difference whether a helper has a type annotation. A finished program has a version of such a helper for each
record it is used with, so one in a `let` that takes "any record with `counts`" changes the array in place too.
Counting a million times in the array of a record took 479 ms before that, and takes about 40 now.

Tests, checks and `dotelm check` run the program that copies.

A list or a constructor whose parts are all written in the code, as `Add 5` or `[ 1, 2, 3 ]`, is made the first time and
then used again. That took the record program from 14 ms to 9.6, as each of its messages was made anew before.

`Dictionary` and `HashSet` keep no order, as `Dict` and `Set` do, but these jobs do not need it. About half of
the array program's time is `Array.set` at scattered places, each of which is found through three or four blocks.

Both arithmetic times move between runs: Elm's has been 2.45 to 3.4 and C#'s 1.7 or 2.3. Elm's costs more than .NET's
own checked instructions because an overflow fault says where it happened and with which numbers. When the second number is written in the code, as in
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
