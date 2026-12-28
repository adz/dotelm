# Elm and .NET

## Libraries of a project

A library with .NET code is a folder with `elm.json`, foreign modules in `src/` and one .NET project. [boundary.md](boundary.md)
shows how to make one. Name it in `dotelm.json`, beside the project's `elm.json`:

```json
{ "libraries": [ "plant" ] }
```

Every command then uses it, and builds its .NET project first when a file in the library's folder has changed. The project
file gets its references to DotElm from the tool, so it only lists its own files and packages. A change in another .NET
project that it refers to is not noticed; save a file of the library to build it again.

`dotelm run` gives a program the clock and the terminal of this machine. A library adds its own services with a public static
method:

```fsharp
[<AddsServices>]
static member Services(services: Services) = services.With<IPlant>(PretendPlant())
```

For a library that `dotelm.json` does not name, give a command `--library DIR` and `--assembly FILE`.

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

`ElmProject` is the folder with `elm.json`; its name becomes the assembly name. Reference each library's .NET project
as an ordinary reference. Elm source errors are build errors. Unchanged Elm projects are not recompiled.

Everything that the application's modules expose can be used:

| Elm | C# |
| --- | --- |
| `total : Order -> Int` in `Shop` | `Shop.total(order)` |
| `checkout : Currency -> Order -> Task String String` | `Shop.checkout(currency, order)` returns a description |
| `largest : Int` | `Shop.largest` |
| `type Order = Empty \| Order (List Line)` | `Shop.Order.Empty.Value`, `new Shop.Order.Order(lines)` |
| `{ name : String, count : Int }` | `new Record_count_name<long, string>(2, "tea")` |

- Run a task description with `Work.Run(task, services)`, or in F# with `task.Start(services, stop)`, which gives an F#
  `Result`. In an Axial flow, use `task.Flow`.
- Record fields are in the order of their names.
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

`image` is the compiled program: one that `Host.Load` read, or `new Image()` when it is linked in. The services are compared with
all that the program can need before any of it runs, even its values. What is missing is a B001, which names the service
and the function that needs it. Give another service to run the same program with a clock that a test controls, or with a
log around the real thing.

`main` is a value whose type implements `IElmProgram`. Elm's `Program` does, and so does a `Task`. A library can have a
class of its own for something else, such as a fixed cycle without messages, and the same host runs it. A `main` of any other type is an error
when the program is made.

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

For tests there is `SimulatedClock`, which skips over waiting. Then one thread runs everything, time moves only when
nothing else can happen, and equal services give equal runs. Work that takes real time can still finish in another order:
two real HTTP requests that do so are different inputs.

## Linked programs and Native AOT

For a program of its own no .NET project is needed: `dotelm build --as exe --aot` makes one
([targets.md](targets.md)). This section is for a host that you write yourself.

Set `<ElmMain>Main.main</ElmMain>` in the importing .NET project to compile a runnable image through the same targets.
The host calls `Host.Run(new Image(), services)` directly. A host whose program must end properly, such as one that controls
equipment, makes a `StopSignals` and gives `Host.Run` its `Token`: .NET otherwise ends at once when a service manager, `kill`
or a closed terminal says stop. Publish the host for `linux-x64` with the MSBuild property
`PublishAot=true` to produce native code. Build the compiler first in the same configuration.
`ElmDotnet` optionally selects the dotnet executable used by the targets, such as a resource-limiting wrapper.

[examples/terminal](../examples/terminal/README.md) has a streaming terminal library, an Elm diagnostic formatter,
a statically linked host, simulated tests, real-pipe tests, and reproducible AOT/JIT measurements.
Its README explains the lock-file restore options.
`Host.Load(Stream)` and compiler/editor hot loading require managed .NET. Native publishing must link Elm ahead of time.
Native faults retain their explicit source location; optional diagnostic stack names can be shortened by inlining.
MSBuild invalidation and linked-image details are in [dev-docs/dotnet.md](../dev-docs/dotnet.md).
