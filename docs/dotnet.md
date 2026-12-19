# Elm in a .NET solution

A C# or F# project compiles an Elm project as part of its own build, and calls it like any other reference.
[examples/shop](../examples/shop) has one Elm project used from both, with one library written in C# and one in F#.

```xml
<ItemGroup>
  <ElmProject Include="../shop" />
  <ElmLibrary Include="../money;../stock" />
  <ProjectReference Include="../money/Example.Money.csproj" />
  <ProjectReference Include="../stock/Example.Stock.fsproj" />
</ItemGroup>
<Import Project="../../../build/Termacy.Elm.targets" />
```

`ElmProject` is the folder with `elm.json`, and its name becomes the assembly's. The .NET side of a library is an ordinary reference. The
Elm is compiled again only when a source, a library or the compiler changed, and an error in it is a build error.

Everything that the application's modules expose can be used:

| Elm | C# |
| --- | --- |
| `total : Order -> Int` in `Shop` | `Shop.total(order)` |
| `checkout : Currency -> Order -> Task String String` | `Shop.checkout(currency, order)` gives a description; `Work.Run(task, services)` does it |
| `largest : Int` | `Shop.largest` |
| `type Order = Empty \| Order (List Line)` | `Shop.Order.Empty.Value`, `new Shop.Order.Order(lines)` |
| `{ name : String, count : Int }` | `new Record_count_name<long, string>(2, "tea")`, with fields in the order of their names |

- A function in an argument is an `Fn<A, B>`, which .NET code makes with a class of its own.
- Nothing has to be started. The first use of anything works out the program's values, once, whichever thread it is on.
- In F#, write `new` before a constructor that has the name of its type: `new Shop.Order.Order(lines)`.
- A fault is an `ElmFault` that names the place in the Elm source.
- A program for a host to run is made with `termacy-elm build --main Main.main` instead, as in [examples/web](../examples/web/README.md).
