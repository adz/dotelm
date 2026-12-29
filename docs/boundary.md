# Calling .NET from Elm

An Elm program can use any .NET library through a small library of your own. `dotelm bind` writes the code between the
two: you name the .NET methods, and call them from Elm like other functions. What they throw, a null, and objects that
have to be closed are taken care of.

You need this when none of dotelm's own packages does the job ([library/README.md](library/README.md) lists those). For
the other direction, C# or F# that calls Elm, see [dotnet.md](dotnet.md).

## An example: a NuGet package

The program will turn Markdown into HTML with the NuGet package [Markdig](https://www.nuget.org/packages/Markdig). These
are the files, and the ones marked with a star are written for you:

```text
markdown/                the library
  elm.json
  Markdown.csproj        names the NuGet package
  markdig.bind.json      names the .NET methods
  Markdig.Bound.cs     * the .NET side
  src/Markdig.elm      * the Elm side
  src/Markdown.elm       what the library offers to programs
page/                    the program, made by dotelm new page
  dotelm.json            names the library
  src/Main.elm
```

**1. Describe the library.** `markdown/elm.json`:

```json
{
    "type": "package",
    "name": "demo/markdown",
    "summary": "Markdown as HTML",
    "license": "BSD-3-Clause",
    "version": "1.0.0",
    "exposed-modules": [ "Markdown" ],
    "elm-version": "0.19.0 <= v < 0.20.0",
    "dependencies": { "elm/core": "1.0.0 <= v < 2.0.0" },
    "test-dependencies": {}
}
```

`markdown/Markdown.csproj`:

```xml
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net8.0</TargetFramework>
  </PropertyGroup>
  <ItemGroup>
    <PackageReference Include="Markdig" Version="1.2.0" />
  </ItemGroup>
</Project>
```

**2. Name the methods.** `markdown/markdig.bind.json`:

```json
{
  "package": "demo/markdown@1.0.0",
  "module": "Markdig",
  "types": {
    "Pipeline": "Markdig.MarkdownPipeline",
    "Context": "Markdig.MarkdownParserContext"
  },
  "functions": [
    {
      "elm": "toHtml",
      "method": "Markdig.Markdown.ToHtml(System.String, Markdig.MarkdownPipeline, Markdig.MarkdownParserContext)",
      "pure": true
    }
  ]
}
```

`types` names the .NET classes that Elm may pass on without looking into them. `pure` says that the same text always
gives the same HTML, and that nothing else happens.

**3. Let dotelm write both sides.**

```bash
dotelm bind markdown/markdig.bind.json --library markdown
```

`src/Markdig.elm` now has the function, with a type that says what can happen. Markdig lets the last two arguments be
null, so each is a `Maybe`:

```elm
toHtml : String -> Maybe Pipeline -> Maybe Context -> Result Failure String
```

**4. Offer what a program needs.** The written module stays inside the library. `markdown/src/Markdown.elm` is the one
that programs see:

```elm
module Markdown exposing (toHtml)

{-| Markdown as HTML.
-}

import Markdig


toHtml : String -> Result String String
toHtml text =
    Markdig.toHtml text Nothing Nothing |> Result.mapError Markdig.failureMessage
```

**5. Use it.** `page/dotelm.json`:

```json
{ "libraries": [ "../markdown" ] }
```

`page/src/Main.elm`:

```elm
module Main exposing (main)

import Markdown
import Task
import Terminal


main : Terminal.Command
main =
    needs Terminal
    Terminal.command <|
        do
            Terminal.write page
            Task.succeed 0


page : String
page =
    case Markdown.toHtml "Bring *two* boxes." of
        Ok html ->
            html

        Err problem ->
            $"This page could not be made: {problem}\n"
```

```bash
dotelm run --project page
```

```text
<p>Bring <em>two</em> boxes.</p>
```

dotelm builds the library's .NET project when something in its folder has changed.

## What you get back

| The list says | The function gives | For |
| --- | --- | --- |
| nothing | `Task Failure answer` | everything that touches the world, or may answer differently next time |
| `"pure": true` | `Result Failure answer` | calculations |
| `"pure": true, "total": true` | `answer` | calculations that never throw |

Leave a word out when you aren't sure that it is true. A method that is async is always a `Task`. An exception becomes
a `Failure`, and `failureName`, `failureCode` and `failureMessage` say what it was. An answer that may be null is a
`Maybe`.

[bind.md](bind.md) has all options, and what every .NET type becomes.

## Three ideas behind it

**A `Task` is a description.** Calling `readText "a.txt"` reads nothing. It gives a value that says what to do, and the
work happens when the program runs it: as `main`, or as a command. So Elm's functions stay pure.

**Every command runs as a process.** `Process.spawn` makes one too. Processes run beside each other, and whatever a
process opened is closed when it ends.

**The host gives the services.** A .NET library may ask for a clock or a database instead of making one. The program
that starts Elm, the host, says which one it gets: `dotelm run` gives the real ones. That is how a test can use a
clock of its own.

## Objects that stay open

A connection or a reader is a .NET object that Elm holds without looking into it. Name its class under `types`. This
list binds a constructor, an async method and `Dispose`:

```json
{
  "package": "demo/lines@1.0.0",
  "module": "Reader",
  "types": { "Reader": "System.IO.StreamReader" },
  "functions": [
    { "elm": "open", "method": "System.IO.StreamReader..ctor(System.String)" },
    { "elm": "readLine", "method": "System.IO.StreamReader.ReadLineAsync(System.Threading.CancellationToken)" },
    { "elm": "close", "method": "System.IO.StreamReader.Dispose()" }
  ]
}
```

An object comes first in the functions that use it, and what is async is one more `Task`:

```elm
open : String -> Task Failure Reader
readLine : Reader -> Task Failure (Maybe String)
close : Reader -> Task Failure ()
```

So the steps are put in order as with any other tasks:

```elm
{-| The first line of a file, or nothing when it is empty.
-}
first : String -> Task String (Maybe String)
first path =
    Reader.open path
        |> Task.andThen Reader.readLine
        |> Task.mapError Reader.failureMessage
```

Nothing here calls `close`, and nothing has to: a reader is closed when the process that opened it ends, however it
ends. `close` is there for a process that goes on for long after its last read.

It also means that what a command opened is gone when that command is done. It can't be kept in the model for the next
message, so do all the work with it in one `Task`. A service that lives as long as the program, such as a pool of
connections, belongs to the host ([foreign.md](foreign.md#a-service-of-the-host)).

Calls to an object that has to be closed take turns, because most .NET objects break when two threads use them.
[bind.md](bind.md#objects-that-have-to-be-closed) says how to allow several calls at once.

## What your library shows

Give programs an ordinary Elm module, never the one that `dotelm bind` wrote. The compiler refuses to expose that one
(R020), or a type of it (R021), so that a program depends on your names and not on those of .NET.

- To hand out a .NET object, wrap it in a type whose constructor stays hidden: `type Handle = Handle Files.Reader`.
- To let a test replace the .NET side, offer a record of functions. In [examples/files](../examples/files/library)
  `Storage` has `read`, `write` and `list`; `Storage.real` uses .NET, and a test makes a record of its own.
- Where a wrong order of calls can damage data, let the Elm side decide the order and prove it:
  [checks.md](checks.md#calls-in-the-right-order).

## When to write the .NET side yourself

| You want | Do |
| --- | --- |
| methods that exist, one call each | `dotelm bind` |
| a test without the .NET side | `dotelm bind`, and a record of functions in Elm |
| something `bind` leaves out, such as an `out` parameter | a small C# method around it, and its Elm side by hand |
| a service that the host gives or replaces, such as a database | write it by hand |
| several .NET calls as one step that can be stopped halfway | write it by hand |

[foreign.md](foreign.md) shows how, in C# and in F#. One library can have both kinds of code.

The codes in this page, such as R020, are explained in [codes.md](codes.md).

## What a program does to the world

`dotelm effects` lists what `main` can reach in .NET, and where. For the [web example](../examples/web/README.md):

```text
service IDatabase: Sqlite.change, used by Main.renameCustomer at src/Main.elm:75
service IDatabase: Sqlite.query, used by Main.listCustomers at src/Main.elm:44
service IWebServer: Server.serve, used by Web.serve at library/src/Web.elm:75
```

`--format json` gives the same as data. `dotelm bind` marks every method that is not pure, so all of those are listed. A
method written by hand is listed when it [says what it does](foreign.md#say-what-it-needs-and-what-it-does).

## What does not work

- Ports. A program that uses one is told so when it is made.
- Libraries with .NET code in programs through C ([targets.md](targets.md)).
- .NET code in the project itself: only a library may have it (R010).
