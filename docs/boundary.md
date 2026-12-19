# The .NET boundary

Everything outside pure Elm goes through one mechanism: an Elm signature without a body, and a .NET method that implements it.
elm/core's primitives, a clock, a database, a web server and the loop that runs a program all use it. The compiler knows none of
them by name.

## Foreign modules

A library says in Elm what it implements in .NET:

```elm
foreign module Clock exposing (Zone, now, inZone)

import Task exposing (Task)

type Zone

now : Task x Int
inZone : Zone -> Int -> String
```

A foreign module has imports, aliases, types without constructors and signatures without definitions, and nothing else (R016).
Only a library may have one (R010); an application is ordinary Elm 0.19. Elm code that belongs with it goes in an ordinary module of
the same library, and that is usually the one to expose.

A library is a folder with `elm.json` and `src`, and an assembly. The assembly names the package, and its methods name what they
implement:

```fsharp
[<assembly: ElmPackage("demo/clock@1.0.0")>]

[<ElmType("Clock.Zone")>]
type Zone(zone: TimeZoneInfo) = inherit ElmValue() ...

type Clocks =
    [<Elm("Clock.now"); Needs(typeof<IClock>)>]
    static member Now<'X>() : Task<'X, int64> =
        Work.Now(fun services -> int64 (services.Get<IClock>().Now))
```

When a program is made, every foreign function it can reach is compared with its method. A missing method, or one with another
type, is an error that shows both types.

| Elm | .NET |
| --- | --- |
| `Int`, `Float`, `Bool`, `String`, `Char` | `long`, `double`, `bool`, `string`, `Rune` |
| `()`, tuples, `List a` | `Unit`, `ElmTuple`, `ElmList<A>` |
| `a -> b` | `Fn<A, B>`, called with `Call`, or `Apply.Call2` and so on for several arguments |
| `Maybe`, `Result`, `Order` | classes of the same names in `Termacy.Elm.Core` |
| a type variable | a type parameter of the method; they may come in any order |
| a type of the foreign module | the class marked with its name |
| a record, as a whole argument | its fields, one parameter each, in the order of their names |

Nothing else crosses: no other records, and no custom types written in Elm, because their classes exist only in the program. A
library takes them apart in Elm, or is given a function that makes them, such as `query : (String -> problem) -> ...`. A method
that wants to say where it was called ends with `string place, long range`.

**Rejected:** generating .NET interfaces from each foreign module, for authors to implement, with keys, request classes and
resolvers for effects. It moves the type error from this compiler's message to the .NET compiler's. For that it needs a build step
before the library can be written at all, and several public types for each function.

## Effects are data

A function that asks for something to be done returns a **description** and does nothing. `Task x a` is such a description; a library can
have others. What it describes happens when an interpreter runs it, with the services of that run:

- `Work.Now` describes work done at once, such as reading a clock.
- `Work.Start` describes work that takes time, and can fail or be stopped.

Both get a `Services`, where the real things are: `services.Get<IClock>()`. So one program runs against a real clock, a simulated one
or a log by being given another service. Nothing is read from static state, and nothing is captured when the description is made.

**A program cannot start without what it needs.** `[Needs(typeof(IClock))]` on a method says which services its work asks for. The
compiler lists them for every foreign function that the program can reach, including ones reached only in a branch or a later
step. `Host.Run` compares that list with what it was given before it works out even the program's own values:

```text
src/Main.elm:13:46: B001: expected a service of type Termacy.Elm.Core.IClock for Elm.Kernel.Process.sleep; found none. Add one with services.With<IClock>(...).
```

The list is every need that could arise, so a program that never reaches a branch still has to be given what the branch needs.
.NET code can lie about its needs or read the clock itself: this is a check, not a sandbox.

## A program is data too

`main` is a value whose type implements `IElmProgram`, which any library's class can do. A host does one thing:

```fsharp
let services = Services.None.With<IClock>(SystemClock())
Host.Run(image, services)
```

It never calls `init` or `update`. Elm's own `Program` is a class in the library for elm/core, holding its three functions, which only its
interpreter calls. A `Task` can be `main` as well. A fixed cycle with no messages, or a web server, is another class in another
library, run by the same host. A `main` of any other type is an error when the program is made.

## How elm/core's programs run

One process runs at a time, until it waits or ends. Whatever comes from outside joins a queue. Timers belong to the
scheduler, which asks the clock to wait until the next is due, so a simulated clock moves on only when nothing else can happen. It
also lets work that takes real time finish first. Equal services therefore give equal runs. Two real HTTP requests that finish in
another order are different inputs.

- A program ends when nothing more can happen: no work, no timers, nothing subscribed to. Stopping it stops all its work.
- Messages of one batch come in the order written. Elm promises none.
- `Random` gets its seed from the clock as in Elm, so a simulated clock also decides it.

Elm's effect modules run unchanged. Their managers handle messages of any program, which Elm's types cannot say, so the profile
(`library-signatures/profile.txt`) describes how a command or subscription is made: the library method gets the module's own functions at a type that stands
for any message, and one of them turns a program's effect into that. No function name of a manager is in the compiler.

**What JavaScript imports from Elm** works the same way. A signature can list functions of its module that its method gets first:

```text
Elm.Kernel.Time.here : () -> Platform.Task x Time.Zone
    given customZone : (Basics.Int -> List.List era -> zone) -> () -> Platform.Task x zone
    in Time.here
```

A name may be another module's, such as `Dict.fromList`. A constructor with a record in it takes the record's fields instead, in the order
of their names. `given : SCHEME` with no names only says the type more generally.

Ports have no .NET side; a program that uses one is told so when it is made.

## Routes

`</>` cannot be used for a new kind of route: the operator belongs to elm/url's parser type, and Elm lets only its own packages declare
operators. A named function does it. An omitted argument is also legal Elm, a function waiting for it, so the error comes
where a link's `String` is needed.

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

`int` matches by reading a segment and giving the number to the function; it builds by taking a number and giving on its text.
`slash` matches one after the other and joins what they build. `get` keeps the path and its handler together in a `Route`, which no longer
shows the handler's type, so routes of any shape are in one list.
