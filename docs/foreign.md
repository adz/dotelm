# Writing the .NET side by hand

`dotelm bind` writes the .NET side of most libraries ([boundary.md](boundary.md)). Write it yourself for two reasons:
`bind` cannot say what you need, or the host must be able to replace the service, as with a clock that a test controls.

## A whole library in C#

This library adds lines to a log file, each with the time. It has five files: `elm.json` as for
[any library](boundary.md#an-example-a-nuget-package), and these. The project file needs no reference to dotelm, which
adds its own when it builds the library. With `net8.0` the library works in programs on .NET 8 and on any later one. With
`net10.0` it can use more of .NET, and programs that use it need .NET 10.

`Log.csproj`:

```xml
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net8.0</TargetFramework>
    <Nullable>enable</Nullable>
    <ImplicitUsings>enable</ImplicitUsings>
  </PropertyGroup>
</Project>
```

`src/LogFile.elm` says in Elm what .NET implements:

```elm
foreign module LogFile exposing (File, open, write)

{-| The .NET side is in Log.cs.
-}

import Task exposing (Task)


type File


open : String -> Task String File
write : File -> String -> Task String ()
```

`Log.cs` implements it:

```csharp
using DotElm;
using DotElm.Core;

[assembly: ElmPackage("demo/log@1.0.0")]

namespace Demo.Log;

[ElmType("LogFile.File")]
public sealed class LogFile(StreamWriter writer) : ElmValue
{
    public StreamWriter Writer => writer;

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<log>");
}

public static class Log
{
    [Elm("LogFile.open"), Effect("files")]
    public static Task<string, LogFile> Open(string path) =>
        Work.Open<string, LogFile>(
            (world, stop) => Try(() => Task.FromResult(new LogFile(new StreamWriter(path, append: true)))),
            file => file.Writer.DisposeAsync().AsTask()
        );

    [Elm("LogFile.write"), Effect("files"), Needs(typeof(IClock))]
    public static Task<string, Unit> Write(LogFile file, string text) =>
        Work.Start<string, Unit>(
            (world, stop) =>
                Try(async () =>
                {
                    var now = DateTimeOffset.FromUnixTimeMilliseconds((long)world.Get<IClock>().Now);
                    await file.Writer.WriteLineAsync($"{now:HH:mm:ss} {text}".AsMemory(), stop);
                    return default(Unit);
                })
        );

    /// What is expected to go wrong becomes an error in Elm. Any other exception is a fault that ends the program.
    static async Task<Result<string, A>> Try<A>(Func<Task<A>> work)
    {
        try
        {
            return new Result<string, A>.Ok(await work());
        }
        catch (Exception problem) when (problem is IOException or UnauthorizedAccessException)
        {
            return new Result<string, A>.Err(problem.Message);
        }
    }
}
```

`src/Log.elm` is the module that programs see, and the only one that `elm.json` exposes:

```elm
module Log exposing (Log, open, write)

{-| A log file with the time before each line.
-}

import LogFile
import Task exposing (Task)


{-| A log that is open.
-}
type Log
    = Log LogFile.File


{-| Opens the file at this path, to add to it.
-}
open : String -> Task String Log
open path =
    needs LogFile
    LogFile.open path |> Task.map Log


{-| Adds a line.
-}
write : Log -> String -> Task String ()
write (Log file) text =
    needs LogFile
    LogFile.write file text
```

The rest of this page explains the parts.

## The Elm side

A foreign module has only these (R016):

- imports
- aliases
- types without constructors
- signatures without definitions

Only a library may have one (R010). Put Elm code that belongs to it in an ordinary module of the same library, which is
usually the one to expose.

## The .NET side

The assembly names the package, and its methods name what they implement. A class for a type of the foreign module
inherits `ElmValue`, which says how two of them are compared and how one is shown.

In F#, a `Task` is an [Axial](https://github.com/adz/Axial) `Flow`, a description of work with typed errors:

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

Elm calls a function without a `Task` where it evaluates it, or not at all, so it may do nothing to the world. When
`dotelm` builds the .NET project of a library, it reads the compiled code of each hand-written method:

| It finds | Then |
| --- | --- |
| An effect in a method that gives no `Task`, `Cmd` or `Sub` | The library is refused (B002), with the path of calls to the effect |
| An effect before a `Task` is handed over, instead of in its work | Refused too (B002) |
| Something that it cannot follow in a method that gives no `Task` | A warning (B003) |

[bind.md](bind.md) says what counts as an effect. Throwing doesn't, and neither does setting up a class's own static
fields. A library that did not change is not read again.

| Elm | .NET |
| --- | --- |
| `Int`, `Float`, `Bool`, `String`, `Char` | `long`, `double`, `bool`, `string`, `Rune` |
| `()`, tuples, `List a` | `Unit`, `ElmTuple`, `ElmList<A>` |
| `a -> b` | `Fn<A, B>`, called with `Call`, or `Apply.Call2` and so on for several arguments |
| `Maybe`, `Result`, `Order` | classes of the same names in `DotElm.Core` |
| a type variable | a type parameter of the method; they may come in any order |
| a type of the foreign module | the class marked with its name |
| a record, as a whole argument | its fields, one parameter each, in the order of their names |

A method written by hand can take and give nothing else: no other records, and no custom types written in Elm, because
their classes exist only in the program. Take them apart in the library's Elm, or let .NET be given a function that
makes them, such as `query : (String -> problem) -> ...`.

A method that wants to say in an error where it was called ends with two more parameters, `string place, long range`.
The compiler fills them in: the module's name, and the position in it.

## Work that is done later

A function that asks for something to be done returns a description, and does nothing itself. The work happens when the
program runs the `Task`. The services come from the `World`, which holds what the host gave this run, and never from
static state.

In F#, write a `Flow` and wrap it:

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

In C#, choose by what the work does:

| Use | For |
| --- | --- |
| `Work.Now` | work done at once, such as reading a clock |
| `Work.Start` | work that takes time, and can fail or be stopped |
| `Work.Open` | opening something that has to be closed, such as a connection, and how to close it |

Several processes may call a service at the same moment, so it has to allow that.

## Closing what was opened

What is opened with `Flow.scopeAcquireRelease` or `Work.Open` is closed when the process that opened it ends: after
success, failure and stopping alike, the last one opened first. Stopping a process with `Process.kill` goes on only once
all of it is closed, so a close that never ends holds up whoever stopped it.

To close something sooner, put a scope around the work that uses it:

```fsharp
flow {
    let! reader = Flow.scopeAcquireRelease openReader (fun reader -> Flow.sync reader.Dispose)
    return! readAll reader
}
|> Flow.scoped
```

## A service of the host

A service is an interface, and the host gives an object for it. The library can bring one for ordinary use:

```csharp
public interface IStock { long? Take(string name, long count); }

public static class RealStock
{
    [AddsServices]
    public static Services Add(Services services) => services.With<IStock>(new Warehouse());
}
```

`dotelm run` calls every method with `AddsServices`. A host of your own gives what it likes, such as a
stock that a test fills: [dotnet.md](dotnet.md#hosting-a-whole-program).

### A simulated service

For [tests of tasks](test.md#tests-of-tasks), a library can bring a simulated service too, in a method with
`AddsSimulatedServices`. The services that this method gets already have a `Power`, which the simulated service uses:

| Of the `Power` | For |
| --- | --- |
| `Step` | Call it before each change, with a few words for the story of a failed test. It fails when the power is off |
| `Seed` | Decides everything that chance would |
| `WhenRestarted` | Takes what is to be done when the computer starts again, such as losing what was not saved |

## Say what it needs and what it does

| Attribute | Means | Without it |
| --- | --- | --- |
| `[Needs(typeof(IClock))]` | the host must give this service | the program starts, and fails when it asks for the service |
| `[Effect("files")]` | it does this to the world without a service | `dotelm effects` does not list the function |

A program is not started without the services that it can need (B001), even for a part that this run would never reach.
`Effect` stops nothing. .NET code can lie about its needs, or read the clock itself: this is a check, not a sandbox.
