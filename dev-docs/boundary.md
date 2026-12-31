# Foreign binding design

For authors of libraries: [boundary.md](../docs/boundary.md) is the guide, [bind.md](../docs/bind.md) the reference of
`dotelm bind`, and [foreign.md](../docs/foreign.md) shows the .NET side by hand. The same boundary serves elm/core's
primitives and the program loop.

## Binding and service discovery

Everything outside pure Elm uses an Elm signature and a .NET method that implements it. The compiler knows no particular
clock, database, server, primitive or program loop by name. When making a program it compares every reached foreign
signature with its method and reports both types on a mismatch or missing binding.

An inline `dotnet` binding in a library has an ordinary Elm definition whose body calls a private foreign value. The Elm
checker resolves its annotation; the CLI uses that type to select a member using the same conversions as `dotelm bind`.
The generated wrapper is cached under `obj/dotelm-inline` and goes through the same type check as a hand-written method.

An Axial `Flow` may fail with an F# union. Its Elm type exists only in the program, so the private foreign value takes
the cases of that type first, as functions that make them, and the wrapper has a type parameter for it (`ForeignCases`).

Service discovery includes every reachable foreign function, even a later step or a branch not taken in a particular
run. `Host.Run` checks that complete list before evaluating the program's own values. This is a check, not a sandbox:
.NET code can misdeclare its needs or read services directly.

**Rejected:** generating .NET interfaces from each foreign module, for authors to implement, with keys, request classes
and resolvers for effects. It moves type errors from this compiler's message to the .NET compiler's.
It needs a build step before the library can be written at all, and several public types for each function.

## Effect-manager profile

Elm's effect modules run unchanged. Their managers handle messages of any program, which Elm's types cannot say, so
`library-signatures/profile.txt` describes how a command or subscription is made: the library method gets the module's
own functions at a type that stands for any message. One turns a program's effect into that.
No function name of a manager is in the compiler. Managers receive subscriptions in reverse batch order, as in Elm.
`Time.every` then prepends each tagger to its interval's list, so equal intervals send messages in batch order.
Commands are handed to managers in batch order.

What JavaScript imports from Elm uses the same binding mechanism. A signature can list module functions that its method
gets first:

```text
Elm.Kernel.Time.here : () -> Platform.Task x Time.Zone
    given customZone : (Basics.Int -> List.List era -> zone) -> () -> Platform.Task x zone
    in Time.here
```

A name may be another module's, such as `Dict.fromList`. A constructor with a record in it takes the record's fields
instead, in the order of their names. `given : SCHEME` with no names only says the type more generally.
