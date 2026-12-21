# How fast compiled programs run

Repeat with `DOTNET_TieredCompilation=0 dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll programs`
after a Release build, with nothing else running. These are the backend trial's four programs, written in Elm
([Programs.elm](../tests/DotElm.Speed/Programs.elm)) and compiled by the real compiler, beside the same algorithms in C# by
hand. Median of 20 runs in milliseconds, 22 December 2026, Intel i5-10310U, .NET 10.0.

| Program | Elm | C# by hand | Ratio |
| --- | --- | --- | --- |
| Arithmetic, 1,000,000 steps | 2.45 | 1.7 or 2.2 | 1.1 to 1.45 |
| 1,000,000 messages to a 12-field record | 23.2 | 21.4 | 1.09 |
| Map, filter and fold 1,000,000 items, own list type | 319 | 296 | 1.08 |
| The same with elm/core's `List` | 175 | 296 | 0.60 |
| AVL tree, 100,000 inserts and lookups | 87 | none written | |

The C# arithmetic takes one of two times, fixed for a whole run. Elm's costs more than .NET's own checked instructions
because an overflow fault says where it happened and with which numbers. When the second number is written in the code, as in
`n - 1`, the check is a single comparison.

elm/core's `map`, `filter` and `foldr` copy a list longer than about 2,000 items backwards before folding it. The compiler
puts such items in an array instead, so 96 MB is allocated where the C# version, which does copy, allocates 160 MB. The same
is done wherever a program says `List.foldl f start (List.reverse items)`. For the other programs Elm and C# allocate the
same.

The trial's tree took 66 ms: it had one class with nulls for empty trees, where a real custom type has a case for each and a
tag (120 MB allocated against 105 MB).

All 100,000 lines of the generated workload, every definition included, take 0.70 s to become core and 2.57 s to become one
assembly of 8.0 MB, of which 0.5 MB is the embedded debugging information that lets faults and debuggers name Elm lines.
A running compiler keeps that core and the module assemblies it has made, so after an edit inside one module only that
module is compiled again and the new version is running within 100 ms. On 21 December 2026 the median of several runs was
45 ms, checking included, on the same machine.
