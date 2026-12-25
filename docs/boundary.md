# The .NET boundary

Write a library with an Elm API and a .NET implementation to use clocks, storage or other services from Elm.
The same boundary serves elm/core's primitives and program interpreters; none is built into the compiler by name.

**Start with [`dotelm bind`](#generated-bindings).** Name the .NET methods and it writes both sides, catches what they
throw and closes what they open. Write a foreign module by hand only for what it cannot bind, or when the host has to be
able to replace the service, as with a clock or a database in a test. Prefer F# for that, where a `Task` is a `Flow`.

## Foreign modules

A library says in Elm what it implements in .NET:

```elm
foreign module Clock exposing (Zone, now, inZone)

import Task exposing (Task)

type Zone

now : Task x Int
inZone : Zone -> Int -> String
```

A foreign module has imports, aliases, types without constructors and signatures without definitions, and nothing else
(R016). Only a library may have one (R010); applications use ordinary Elm 0.19. Put associated Elm code in an ordinary
module of the same library, usually the one to expose.

A library is a folder with `elm.json` and `src`, and an assembly. A project names the folder under `libraries` in its
`dotelm.json`, and dotelm builds the .NET code when it has changed. For a library that is not named there, a command takes
`--library DIR` and `--assembly FILE`. The assembly names the package; its methods name what
they implement:

```fsharp
[<assembly: ElmPackage("demo/clock@1.0.0")>]

[<ElmType("Clock.Zone")>]
type Zone(zone: TimeZoneInfo) = inherit ElmValue() ...

type Clocks =
    [<Elm("Clock.now"); Needs(typeof<IClock>)>]
    static member Now<'X>() : Task<'X, int64> =
        Task(Flow.envWith (fun (world: World) -> int64 (world.Get<IClock>().Now)))
```

When a program is made, every foreign function it can reach is compared with its method. A missing method, or one with
another type, is an error that shows both types.

| Elm | .NET |
| --- | --- |
| `Int`, `Float`, `Bool`, `String`, `Char` | `long`, `double`, `bool`, `string`, `Rune` |
| `()`, tuples, `List a` | `Unit`, `ElmTuple`, `ElmList<A>` |
| `a -> b` | `Fn<A, B>`, called with `Call`, or `Apply.Call2` and so on for several arguments |
| `Maybe`, `Result`, `Order` | classes of the same names in `DotElm.Core` |
| a type variable | a type parameter of the method; they may come in any order |
| a type of the foreign module | the class marked with its name |
| a record, as a whole argument | its fields, one parameter each, in the order of their names |

Nothing else crosses: no other records, and no custom types written in Elm, because their classes exist only in the
program. A library takes them apart in Elm, or is given a function that makes them, such as
`query : (String -> problem) -> ...`.
A method that wants to say where it was called ends with `string place, long range`.

## Generated bindings

`dotelm bind LIST --library DIR` writes a foreign module and its C# for .NET methods named in a JSON list, so that
nothing has to be written by hand. Both files are kept with the library and can be read; `--check` says whether they
are still what the list makes. [examples/files](../examples/files/library/files.bind.json) binds files and the
environment:

```json
{
  "package": "example/files@1.0.0",
  "module": "Files",
  "types": { "Reader": "System.IO.StringReader" },
  "functions": [
    { "elm": "combine", "method": "System.IO.Path.Combine(System.String, System.String)", "pure": true },
    { "elm": "readText", "effect": "files", "method": "System.IO.File.ReadAllTextAsync(System.String, System.Threading.CancellationToken)" },
    { "elm": "readLine", "method": "System.IO.StringReader.ReadLine" }
  ]
}
```

```elm
combine : String -> String -> Result Failure String
readText : String -> Task Failure String
readLine : Reader -> Task Failure (Maybe String)
```

- Every method is a `Task`, unless the list says `"pure"`: then it is a `Result`, or a plain value with `"total"`.
  A method wrongly called pure can make a proof false; one wrongly left a `Task` costs only convenience.
- `dotelm bind` looks into the compiled code of each `"total"` method and of all that it calls. When it finds a way to
  throw, or can't rule one out, it says so and goes on: `System.Math.Abs(System.Int64)` throws for the lowest number, and
  an argument that is an `Int32` can't hold every `Int`. Leave `"total"` out there, and the answer is a `Result`.
- Every exception becomes a `Failure`, with the exception's type name, `HResult` and message. A stopped process is
  stopped, not failed. What a method can throw is not in .NET's metadata, so everything is caught.
- A `null` follows .NET's nullability information: an argument that may be null is a `Maybe`, and so is an answer that
  may be null or that the library says nothing about, unless the list says `"neverNull"`. An answer marked never null
  is checked all the same, and a null is a `Failure`.
- An array, or a collection such as `IEnumerable<T>` or `List<T>` that a method gives, is a `List`, read in full
  while the method is called. An argument may be a `List` where .NET would accept an array.
- A dictionary is a `List ( key, value )`: `Dict.fromList` makes it a `Dict`. Of two pairs with one key the last counts.
- An enum's value is a `String` with its name, and the module's documentation lists the names. Another name is a
  `Failure`. Write a custom type for it in the module you expose.
- A generic class or method is bound with its types: `System.Linq.Enumerable.Distinct<System.String>(...)`, or
  `"Names": "System.Collections.Generic.Stack<System.String>"`. .NET does not say whether its items may be null, so
  text in it is a `Maybe`, for answers unless the list says `"neverNull"`.
- Async methods are given the token that stops them. A method that is not async gets a thread of its own.
- A .NET class named under `"types"` is an Elm type that cannot be looked into. An instance method takes it first, a
  constructor (`Type..ctor(...)`) gives one.
- `"effect"` says in a word what a method does to the world, and `dotelm effects` lists it. Without one the word is the
  .NET class. A pure method has none.
- A method that cannot be bound, such as one with an `out` parameter, is left out, and the module's documentation
  says why.

Elm cannot compare two such classes with `==`: as with functions, that is an error when it runs.

### Objects that have to be closed

A class under `"types"` that is `IDisposable` or `IAsyncDisposable`, such as a reader or a connection, is held by a
handle:

- It is closed when the process that opened it ends, or the scope around it, after success, failure and stopping
  alike. To close it sooner, bind its `Dispose()`. Closing again does nothing.
- Using it after that is a `Failure` named `System.ObjectDisposedException`; the .NET object is not called.
- Closing asks a call that is still using it to stop, and waits for that call.
- Calls take turns. For a class that allows several at once, write
  `"Client": { "class": "System.Net.Http.HttpClient", "shared": true }`.
- A method that gives such an object is taken to open it. Where the library keeps it and closes it itself, give that
  function `"borrowed": true`.
- No method that uses one can be pure, and one that takes or gives a collection of them is left out.

A class that is not disposable is passed as it is, and its calls do not take turns: if it can change, do not use it from
two processes at once.

A library may not expose the module that `dotelm bind` writes (R020): the compiler knows it from the list beside
elm.json. The library exposes a module of its own instead, such as a record of functions, so that a program sees only
Elm types and a test can give it another record. In the example, `Storage` offers `read`, `write` and `list`, and
`Storage.real` uses `Files` for them.

Nor may anything it exposes show a type of that module (R021). To hand out a .NET object, put it in a custom type whose
constructor is not exposed, such as `type Handle = Handle Files.Reader`.

## Calls that must come in the right order

Where a wrong order can damage data, write the order as an `update` for the .NET library: its messages are the replies,
and what it asks for next is an ordinary type instead of a `Cmd`. A proof can look into that, and not into a `Task`:

```elm
op : Phase statement -> Maybe (Op statement)
next : Reply -> Phase statement -> Phase statement
```

One small function calls .NET for each `Op` and passes the reply to `next`. Elm's own scheduler works like this: a `Task`
is data, and one loop performs it. In the web example,
[Transaction.Protocol](../examples/web/library/src/Transaction/Protocol.elm) runs statements that all happen or none, and
[its checks](../examples/web/library/checks/TransactionChecks.elm) are proved for any number of statements and any reply:
each call is allowed when it is made, no statement is skipped, and it ends as committed only after a commit that worked.

```bash
dotelm prove --project examples/web/library --full
dotelm mutate --project examples/web/library --full
```

The proof is about the protocol. That SQLite answers truthfully is tested, with random statements against a real
database. Let the library say what it can about its own state: the protocol does not guess when SQLite undoes a
transaction by itself, because each reply says whether one is open.

## What a program can do

`dotelm effects --project DIR --main Main.main` lists what the program can do to the world outside: each effect and
each service its host must give it, with the .NET function and one place that uses it. For the
[web example](../examples/web/README.md), given its library and assembly, it prints:

```text
service IDatabase: Sqlite.change, used by Main.renameCustomer at src/Main.elm:75
service IDatabase: Sqlite.query, used by Main.listCustomers at src/Main.elm:44
service IWebServer: Server.serve, used by Web.serve at library/src/Web.elm:75
```

Only what `main` can reach is listed, whether or not a run goes that far. `--format json` gives the same as data. The
list informs and blocks nothing. It is as good as the marks on the .NET code: `dotelm bind` marks every method that is
not pure, and a function written by hand is listed only if it has `[Needs]` or `[Effect("files")]`.

## Effects are data

A function that asks for something to be done returns a **description** and does nothing. `Task x a` is one such
description; a library can have others. What it describes happens when an interpreter runs it, with that run's services:

A `Task` is an [Axial](https://github.com/adz/Axial) `Flow`. A library in F# writes one and wraps it:

```fsharp
[<Elm("Stock.reserve"); Needs(typeof<IStock>)>]
static member Reserve(count: int64, name: string) : Task<string, int64> =
    Task<_, _>(
        flow {
            let! stock = Flow.envWith (fun (world: World) -> world.Get<IStock>())
            match stock.Take(name, count) with
            | Some left -> return left
            | None -> return! Flow.fail $"too few of {name}"
        }
    )
```

A library in C# makes the same from .NET's tasks:

- `Work.Now` describes work done at once, such as reading a clock.
- `Work.Start` describes work that takes time, and can fail or be stopped.
- `Work.Open` describes opening something that has to be closed, such as a connection or a file, and how to close it.

Each gets a `World`, where the real things are: `world.Get<IClock>()`. Give another service to run against a real
clock, a simulated one or a log. Nothing is read from static state or captured when the description is made. Several
processes may call a service at the same moment, so it has to allow that.

**What is opened is closed by the runtime.** Elm code cannot forget to close something, because it never closes
anything: whatever was opened with `Flow.scopeAcquireRelease` or `Work.Open` is closed when the process that opened it ends. That is so whether the process
ended well, failed or was stopped, and things are closed in the reverse order to which they were opened. A
`Process.kill` goes on only once the stopped process has closed everything. A library that wants something closed
sooner puts a scope around the work using it:

```fsharp
flow {
    let! reader = Flow.scopeAcquireRelease openReader (fun reader -> Flow.sync reader.Dispose)
    return! readAll reader
}
|> Flow.scoped
```

Each Elm command runs as its own process, so whatever one command opens is closed when it ends.

**A program cannot start without what it needs.** `[Needs(typeof(IClock))]` on a method names the services its work asks
for. The compiler lists them for every reachable foreign function, including ones reached only in a branch or later
step. `Host.Run` compares the list with what it was given before evaluating even the program's own values.

For example, a call to `Elm.Kernel.Process.sleep` at `src/Main.elm`, line 13, column 46, would get B001 if
`DotElm.Core.IClock` were missing. The diagnostic names the expected service, says none was found, and asks you to
add it with `services.With<IClock>(...)`.

The list covers every possible need: even a program that never reaches a branch must be given what the branch needs.
.NET code can lie about its needs or read the clock itself: this is a check, not a sandbox.

## A program is data too

`main` is a value whose type implements `IElmProgram`, which any library's class can do. A host does one thing:

```fsharp
let services = Services.None.With<IClock>(SystemClock())
Host.Run(image, services)
```

It never calls `init` or `update`. Elm's `Program` is a class in the library for elm/core. It holds three functions,
called only by its interpreter. A `Task` can be `main` too. A fixed cycle with no messages, or a web server, is another
class in another library, run by the same host. A `main` of any other type is an error when the program is made.

## How elm/core's programs run

`update` runs alone, one message at a time, on a model that nothing else changes. Every command and subscription is a
process of its own, and processes run at the same time on several threads. What they send waits in one queue for
`update`. So a long calculation in a `Task` does not hold up `update`, and one in `update` holds up every message.

With a clock that skips, such as `SimulatedClock`, one thread runs everything, and time moves only when nothing else can
happen. Then equal services give equal runs. Work taking real time can still finish in another order: two real HTTP
requests that do so are different inputs.

- A program ends when no work, timers or subscriptions remain. Stopping it stops all its work.
- Messages of one batch come in any order, as Elm says. Steps that need an order belong in one `Task`.
- `Process.kill` stops a process at its next step. A calculation inside one step is not interrupted yet.
- `Random` gets its seed from the clock as in Elm, so a simulated clock also decides it.

Elm's effect modules run unchanged. Their binding profile and the design choices behind foreign binding are described
in [dev-docs/boundary.md](../dev-docs/boundary.md).

Ports have no .NET side; a program that uses one is told so when it is made.

## Routes

`</>` cannot be used for a new kind of route: it belongs to elm/url's parser type, and only Elm's own packages may
declare operators. Use a named function. An omitted argument is legal Elm, a function waiting for it, so the error
comes where a link's `String` is needed.

One value both matches and builds, in ordinary Elm:

```elm
type Path a b =
    Path
        { match : a -> List String -> Maybe ( b, List String )
        , build : (String -> b) -> a
        }

s : String -> Path a a
int : Path (Int -> a) a
slash : Path a b -> Path b c -> Path a c
link : Path a String -> a
get : Path a (Task Problem Response) -> a -> Route
```

`int` matches by reading a segment and giving the number to the function; it builds by taking a number and giving on
its text. `slash` matches one after the other and joins what they build. `get` keeps the path and handler together in a
`Route` that no longer shows the handler's type, so routes of any shape are in one list.
