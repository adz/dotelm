# dotelm bind

This page has everything that a binding list can say, and what each .NET type becomes in Elm.
[boundary.md](boundary.md) shows a whole library made this way; read that first.

```bash
dotelm bind LIST --library DIR
dotelm bind LIST --library DIR --check
```

The first writes an Elm module and its C# in the library folder `DIR`, for the .NET methods that the JSON file `LIST`
names. Keep both files with the library, and never edit them: change the list and run the command again. The second
writes nothing, and exits with 1 when the files are not what the list makes.

Methods are looked for in .NET itself, and in the packages and projects that the library's .NET project refers to.

## The list

[examples/files](../examples/files/library/files.bind.json) binds files and the environment:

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

It makes these functions:

```elm
combine : String -> String -> Result Failure String
readText : String -> Task Failure String
readLine : Reader -> Task Failure (Maybe String)
```

| Key | What it says |
| --- | --- |
| `package` | the library's name and version, as in its `elm.json` |
| `module` | the Elm module to write |
| `namespace` | the C# namespace, if it should not be the module's name |
| `types` | the .NET classes that Elm may hold without looking into them, by the name they get in Elm |
| `functions` | the methods, each with the options below |

This is how a method or class is written:

| To name | Write |
| --- | --- |
| A method | `System.IO.StringReader.ReadLine` |
| A method with overloads | with its parameter types: `System.IO.Path.Combine(System.String, System.String)` |
| A constructor | `System.IO.StreamReader..ctor(System.String)` |
| A generic method | with its types: `System.Linq.Enumerable.Distinct<System.String>(...)` |
| A generic class | with its types: `"Names": "System.Collections.Generic.Stack<System.String>"` |

- **A method of an object** takes that object first in Elm.
- **A method that cannot be bound,** such as one with an `out` parameter, is left out. The command and the module's
  documentation say why.

## Options of a function

| Option | Write it when | Without it |
| --- | --- | --- |
| `"pure": true` | the same arguments always give the same answer, and nothing else happens | the function is a `Task` |
| `"pureBecause": "…"` | you can explain a claim the code cannot show | an unknown claim gives a warning |
| `"total": true`, beside `pure` | it can never throw | the answer is a `Result Failure` |
| `"neverNull": true` | the answer is never null, though the library does not say so | such an answer is a `Maybe` |
| `"effect": "files"` | `dotelm effects` should show a better word than the .NET class | it shows the class |
| `"borrowed": true` | the library closes the object that this gives | the caller owns it, and it is closed for them |

- **Purity is checked in the compiled .NET code.** A call to a known effect or a write to the caller's data or
  to static state in library code gives an error with the call path (B002). Initializing a type's own fields
  or filling a compiler-generated lambda cache is not itself an effect. The checker reads the shared .NET
  frameworks and FSharp.Core to prove purity, not to report errors from their internal calls or writes.
- **Uncertain work gives a warning (B003).** This includes work that an ordinary callback or iterator can do
  later, and a returned interface or unsealed class whose callable code cannot be proved pure. DotElm's own
  `Task`, `Cmd` and `Sub` can hold descriptions of work; computing their arguments still counts as work now.
  A nonempty `pureBecause` silences only the warning.
- **When in doubt, leave `pure` out.** A wrong claim can make a proof false. For example, `Int32.Parse(string)`
  uses the current culture. Use fixed rules for parsing, as the example's `DecimalInteger.Parse` does.
- **These cannot be pure:** an async method, one that can be stopped, and one that gives nothing.
- **When you doubt whether it is total,** leave that out as well. `dotelm bind` looks into the compiled code of each
  `total` method and of all that it calls. When it finds a way to throw, or can't rule one out, it says so and goes on:
  `System.Math.Abs(System.Int64)` throws for the lowest number, and an argument that is an `Int32` can't hold every
  `Int`.
- **An answer marked `neverNull`** is still checked, and a null is a `Failure`.

## What each type becomes

| .NET | Elm |
| --- | --- |
| whole numbers, `bool`, `string` | `Int`, `Bool`, `String` |
| `double`, `float` | `Float` |
| a method that gives nothing | `Task Failure ()` |
| `Task<T>`, `ValueTask<T>` | `Task Failure` of what `T` becomes |
| something that may be null | `Maybe` |
| an array, `IEnumerable<T>`, `List<T>` | `List` |
| a dictionary | `List ( key, value )` |
| an enum | `String`, the name of its value |
| a class named under `types` | a type that cannot be looked into |
| `CancellationToken` | nothing: .NET is given the token that stops the process |

- **Null.** .NET's nullability information decides. An argument that may be null is a `Maybe`, and so is an answer that
  may be null or that the library says nothing about. .NET does not say whether the items of a generic type may be null,
  so text in one is a `Maybe` too, for answers unless the list says `neverNull`.
- **Collections.** One that a method gives is read in full while the method is called. An argument may be a `List` where
  .NET would accept an array.
- **Dictionaries.** `Dict.fromList` makes the list a `Dict`. Of two pairs with one key the last counts.
- **Enums.** The module's documentation lists the names. Another name is a `Failure`. Write a custom type for it in the
  module that your library exposes.
- **Classes.** Elm cannot compare two of them with `==`: as with functions, that is an error when the program runs.
- **Threads.** A method that is not async gets a thread of its own, so it does not hold up others.

## Failures

Every exception becomes a `Failure`, because .NET's metadata does not say what a method can throw. The module has three
functions for it:

| Function | Gives the exception's |
| --- | --- |
| `failureName` | type |
| `failureCode` | `HResult` |
| `failureMessage` | text |

A stopped process is stopped, not failed.

## Objects that have to be closed

This is about a class under `types` that is `IDisposable` or `IAsyncDisposable`, such as a reader or a connection.

**When it is closed.** When the process that opened it ends, after success, failure and stopping
alike. To close it sooner, bind its `Dispose()` too. Closing it twice does nothing.

**After that.** Using it is a `Failure` named `System.ObjectDisposedException`, and the .NET object is not called.

**While it is used.** Calls take turns, because most .NET objects break when two threads use them. Closing asks a call
that is still using it to stop, and waits for that call. For a class that allows several calls at once, say so:

```json
"types": { "Client": { "class": "System.Net.Http.HttpClient", "shared": true } }
```

No method that uses such an object can be pure, and one that takes or gives a collection of them is left out.

A class that need not be closed is passed as it is, and its calls do not take turns. If it can change, do not use it
from two processes at once.
