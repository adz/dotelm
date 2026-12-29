# Elm and .NET

## Libraries of a project

A library with .NET code is a folder with `elm.json`, foreign modules in `src/` and one .NET project.
[boundary.md](boundary.md) shows how to make one. Name it in `dotelm.json`, beside the project's `elm.json`:

```json
{ "libraries": [ "plant" ] }
```

- **Every command uses it,** and builds its .NET project first when a file in the library's folder has changed.
- **The project file** gets its references to DotElm from the tool, so it only lists its own files and packages.
- **A change in another .NET project** that it refers to is not noticed. Save a file of the library to build it again.
- **A library that `dotelm.json` does not name** is given to a command with `--library DIR` and `--assembly FILE`.

`dotelm run` gives a program the clock and the terminal of this machine. A library adds its own services with a public
static method:

```fsharp
[<AddsServices>]
static member Services(services: Services) = services.With<IPlant>(PretendPlant())
```

## Elm in a .NET solution

Call Elm functions from C# or F#, and compile the Elm project as part of your .NET solution's build.
For example, add the shop project and its libraries to a .NET project:

[examples/shop](../examples/shop) contains complete C# and F# callers, with one library written in each language.

```xml
<ItemGroup>
  <ElmProject Include="../shop" />
  <ElmLibrary Include="../money;../stock" />
  <ProjectReference Include="../money/Example.Money.csproj" />
  <ProjectReference Include="../stock/Example.Stock.fsproj" />
</ItemGroup>
<Import Project="../../../build/DotElm.targets" />
```

The project can be for .NET 8 or later. Building it takes a .NET SDK of 10 or later, as dotelm runs on that.

`ElmProject` is the folder with `elm.json`; its name becomes the assembly name. Reference each library's .NET project
as an ordinary reference. Elm source errors are build errors. Unchanged Elm projects are not recompiled.

Everything that the application's modules expose can be used:

| Elm | C# |
| --- | --- |
| `total : Order -> Int` in `Shop` | `Shop.total(order)` |
| `checkout : Currency -> Order -> Task String String` | `Shop.checkout(currency, order)` returns a description |
| `largest : Int` | `Shop.largest` |
| `type Order = Empty \| Order (List Line)` | `Shop.Order.Empty.Value`, `new Shop.Order.Order(lines)` |
| `type alias Line = { name : String, count : Int }` | `new Shop.Line { name = "tea", count = 2 }` |
| `{ name : String, count : Int }` | `new Record_count_name<long, string>(count: 2, name: "tea")` |

- Run a task description with `Work.Run(task, services)`, or in F# with `task.Start(services, stop)`, which gives an F#
  `Result`. In an Axial flow, use `task.Flow`.
- `Shop.Line` is there when `Shop` exposes `Line` and something that is exposed takes or gives such a record. Leaving out a
  field is an error in C# and F#. An alias with parameters is generic, and one such as `{ rest | name : String }` has no class.
- In Elm all records with the same fields are one type, whatever their aliases. In .NET that type is `Record_count_name`,
  with its fields in the order of their names. `Shop.Line` becomes one where a function takes it, and
  `Shop.Line line = Shop.dearest(order)` goes the other way. Inside a list or another type only the record itself fits,
  such as `ElmList<Record_count_name<long, string>>`, which a `using` can give a short name.
- The names are those of Elm, also where .NET would have a capital. So `JsonSerializer` writes a `Shop.Line` of numbers,
  texts and Booleans with the names that Elm has, and refuses to read one without all fields.
- In F#, `Shop.cost (Shop.Line(name = "tea", count = 2L))` works. A result is a `Record_count_name`: read its fields
  directly, or make a `Shop.Line` of it with `Shop.Line.op_Implicit`. With only the type written, as in
  `let line: Shop.Line = result`, F# warns with FS3391, which strict builds refuse. An `ElmList<Shop.Line>` is not an
  `ElmList<Record_count_name<int64, string>>`, so a list has to be made of records.
- **What .NET code hands in is checked against the rules,** as nothing proved that call. A value that breaks a `requires`,
  or an `invariant` of a type alias that the signature names, is refused with an `ElmFault`:
  `F010: expected a condition or invariant that holds; found requires: Line.invariant1 of line.` Calls from Elm are proved,
  and go past the check.
- **To answer bad input instead of failing,** expose a function without the rule that tests the values and gives a `Result`.
- **A constructor that a module hides is hidden from .NET too.** Such a value comes only from the module's own functions.
- **What a .NET function gives back:** nothing is believed of a value that comes in a `Task`, so code that hands it to a
  function with a rule is refused until it tests the value first.
- **A result without a `Task`** can be any value of its type too, and a different one each time. With `Rates.tax : Int ->
  Int`, a function with `ensures result >= 0` is refused when it gives `Rates.tax price`, and proved when it gives
  `max 0 (Rates.tax price)`. The refusal can say `does not hold when Rates.tax gives -1, with price 0`. This is a case
  Elm has to handle safely, not a result observed by running the .NET code. A proof does not cover an exception
  that the .NET code throws.
- A function in an argument is an `Fn<A, B>`, which .NET code makes with a class of its own.
- Nothing has to be started. The first use of anything works out the program's values, once, whichever thread it is on.
- In F#, write `new` before a constructor that has the name of its type: `new Shop.Order.Order(lines)`.
- A fault is an `ElmFault` that names the place in the Elm source.
- For a host-run program, select `Main.main` with the build option `--main`, as in
  [examples/web](../examples/web/README.md).

## Hosting a whole program

A host gives a program its services and runs it:

```fsharp
let services = Services.None.With<IClock>(SystemClock())
Host.Run(image, services)
```

`image` is the compiled program: one that `Host.Load` read, or `new Image()` when it is linked in. The services are
compared with all that the program can need before any of it runs, even its values. What is missing is a B001, which
names the service and the function that needs it. Give another service to run the same program with a clock that a test
controls, or with a log around the real thing.

`main` is a value whose type implements `IElmProgram`. These do, and any other is an error when the program is made:

- Elm's `Program`
- a `Task`
- a class of a library for something else, such as a fixed cycle without messages

### How a program with messages runs

- **`update` runs alone**, one message at a time, on a model that nothing else changes. The host never calls `init` or
  `update` itself.
- **Each command and subscription is a process of its own.** Processes run at the same time on several threads, and what
  they send waits in one queue. A long calculation in a `Task` does not hold up `update`; one in `update` holds up every
  message.
- **Messages of one batch come in any order**, as Elm says. Steps that need an order belong in one `Task`.
- **It ends** when no work, timers or subscriptions remain. Stopping it stops all its work.
- **`Process.kill`** stops a process at its next step, and goes on once that has closed what it opened. A calculation
  inside one step is not interrupted yet.
- **`Random`** gets its seed from the clock, as in Elm.

For tests there is `SimulatedClock`, which skips over waiting:

- One thread runs everything.
- Time moves only when nothing else can happen.
- Equal services give equal runs. Work that takes real time can still finish in another order, as two real HTTP requests
  can. In [tests of tasks](test.md#tests-of-tasks) that is a fault.

## Linked programs and Native AOT

For a program of its own no .NET project is needed: `dotelm build --as exe --aot` makes one
([targets.md](targets.md)). This section is for a host that you write yourself.

In the .NET project that imports the targets:

| Set | For |
| --- | --- |
| `<ElmMain>Main.main</ElmMain>` | a compiled program that the host can run |
| `PublishAot=true`, when it is published for `linux-x64` | machine code. Build the compiler first in the same configuration |
| `ElmDotnet` | another dotnet executable for the targets, such as one that limits memory. It can be left out |

- **The host** calls `Host.Run(new Image(), services)`.
- **A program that must end properly,** such as one that controls equipment, needs a host that makes a `StopSignals` and
  gives `Host.Run` its `Token`. .NET otherwise ends at once when a service manager, `kill` or a closed terminal says
  stop.
- **`Host.Load(Stream)`** and loading new versions while the program runs need ordinary .NET. Machine code has to have
  the Elm part linked in.
- **A fault** still names its place in the Elm source. The names of .NET's own stack can be fewer.

[examples/terminal](../examples/terminal/README.md) shows such a host, with tests and measurements of both ways. More
about the targets is in [dev-docs/dotnet.md](../dev-docs/dotnet.md).
