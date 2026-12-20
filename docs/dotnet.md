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

## Linked programs and Native AOT

Set `<ElmMain>Main.main</ElmMain>` in the importing .NET project to compile a runnable image through the same targets.
The host calls `Host.Run(new Image(), services)` directly; the linker can then see the generated code and foreign-library calls.
`dotnet publish -r linux-x64 -p:PublishAot=true` publishes that host as native code. Build the compiler first in the same configuration.
`ElmDotnet` optionally selects the dotnet executable used by the targets (for example, a resource-limiting wrapper).

[examples/terminal](../examples/terminal/README.md) has a streaming terminal library, a diagnostic formatter written in Elm,
a statically linked host, simulated tests, real-pipe tests, and reproducible AOT/JIT measurements.
Its README gives the patched runtime version required with this SDK and explains the lock-file restore options.
`Host.Load(Stream)` and compiler/editor hot loading require managed .NET: native publishing must link the Elm assembly ahead of time.
Native faults retain their explicit source location; optional diagnostic stack names can be shortened by inlining.
