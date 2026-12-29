# dotelm

Vibe coding means that you say what you want, an AI writes the program, and nobody reads every line. That works until
it matters whether the program is right. A compiler finds parts that don't fit together, and tests find the mistakes
that somebody thought of. What gets through is the case that nobody tried, and the function that quietly reaches a file
or the network.

dotelm is a compiler that looks for those mistakes before the program runs, and answers fast enough to ask after every
edit. Its language is [Elm](https://elm-lang.org), which is small and pure: a function gives the same answer for the
same arguments, changes nothing in secret, and can't reach outside without its type saying so. That is what makes it
possible to prove things about ordinary code.

It is made for two kinds of program:

- **Programs that an AI writes for you.** You agree on what must hold, which is short. dotelm holds the code to it.
- **Programs that control equipment,** where a mistake breaks something real.

## What you get

- **One answer to "is it right?"** `dotelm check` looks at types, conditions and tests together, and says where and why
  something is wrong. A person and an AI agent read the same answer.
- **Conditions that are proved.** You write what must always hold beside the code. dotelm proves it for every input,
  shows an input that breaks it, or says that it could only test it.
- **Effects you can see.** The type says that a function does something outside, and `needs` says what it may reach.
- **Quick answers.** With the checker running, an answer after an edit takes about 0.1 seconds, in 100 lines and in
  100,000. Without it, that takes 3.5 seconds and up to 28 ([getting started](docs/getting-started.md)).
- **Ordinary .NET.** The result is a library for C# and F#, or a program of its own.

## When an AI writes the code

| The question | What dotelm gives |
| --- | --- |
| How does the agent know how to begin? | `dotelm new` makes a project with instructions and guides for it |
| How does it know that it is done? | `dotelm check` gives it the same answer as you, also as an MCP tool |
| What should I read? | the conditions, the types and the `needs` lines, and not every function |
| Did it forget something? | `dotelm mutate` changes the code in small ways, and says which change nobody would notice |

In a first comparison, one model built the same order desk in C# and in dotelm, in 8 steps:

| | Runs | Without a mistake | Million tokens |
| --- | --- | --- | --- |
| C# | 2 | 1 | 2.0 and 2.7 |
| dotelm, not asked for conditions | 3 | 3 | 1.5 to 2.4 |
| dotelm, asked for conditions | 1 | 1 | 5.4 |

That is one kind of program, one model and few runs, and our guide was improved on these same steps. So it is a first
sign and no proof. Conditions cost an agent more, so `dotelm new` asks it for tests, and for conditions only where a
mistake costs much. With `--control` it does ask for them.

## What purity gives

This is what dotelm does today because functions are pure:

| Because | dotelm can |
| --- | --- |
| the same arguments always give the same answer | prove a condition for every input, and run thousands of cases without setting anything up |
| an answer can't depend on something hidden | keep what it proved and tested, and do again only what an edit can touch |
| functions can't disturb one another | check on all cores at once |
| a decision depends only on what it was given | replay the recording of a control program, and show the first decision that is different now |
| everything outside goes through a `Task` | test in a simulated computer, where 200 runs each lose power at another moment |
| nobody can see how a result is made | join several list steps into one loop, leave out work that nobody uses, and change records and arrays in place when nobody else has them |

The last row is for finished programs; tests and proofs run the code as you wrote it.

## What it can't do

- **Not everything can be proved.** Whole numbers, records, lists and your own types often can. Decimal numbers, `Dict`
  and most work on text are tested instead, and the answer says so.
- **A proof is about the condition you wrote.** It doesn't know what you forgot, though `dotelm mutate` helps to find
  that. It also relies on the compiler being right ([checks and proofs](docs/checks.md)).
- **It is young.** It runs on Linux, and has not been used in production yet.

## Conditions

```elm
take : Int -> Int -> ( Int, Int )
take wanted onShelf =
    requires wanted >= 0 && onShelf >= 0
    ensures Tuple.first result + Tuple.second result == onShelf
    ensures Tuple.second result >= 0
    if wanted >= onShelf then
        ( onShelf, 0 )

    else
        ( wanted, onShelf - wanted )
```

This takes things from a shelf, and says that nothing gets lost and that the shelf never holds less than nothing.
`requires`, `ensures` and `invariant` are conditions, and they never change what a program does.

| Command | What it does |
| --- | --- |
| `dotelm check` | says whether the program is right: its types, conditions and tests in one answer |
| `dotelm prove` | answers each condition: proved for every 64-bit input, failing with arguments that show it in compiled code, or not yet proved, with how much was tested |
| `dotelm mutate` | breaks the code on purpose, to find conditions too weak to notice |
| `dotelm build --release` | refuses to build until everything is proved, or listed as an exception with a reason |

There are four more additions to Elm ([language.md](docs/language.md)):

| Addition | For |
| --- | --- |
| `do` | steps one after another |
| `$"Order {number}"` | a text with values in it |
| `needs` | what a `Task` may reach outside ([below](#effects-task-and-needs)) |
| `_` | a part that is still to be written |

## Effects: `Task` and `needs`

A function that does something to the world gives a `Task`. The type says **that** it does something, and `needs` says
**what** it may reach:

```elm
line : String -> Int -> String
line name count =
    $"{count} {name}"


add : String -> Int -> Task String ()
add name count =
    needs FileSystem, Terminal
    do
        FileSystem.appendLine "orders" (line name count)
        Terminal.writeLine "Saved."
```

| Part | What it says |
| --- | --- |
| `line` gives a `String`, no `Task` | it only calculates, and can reach nothing outside |
| `add` gives a `Task String ()` | it does something, can fail with a `String`, and gives nothing back |
| `needs FileSystem, Terminal` | it reaches files and the terminal, and nothing else, also through the functions that it calls |

`dotelm check` compares the line with what the function really reaches. With only `needs FileSystem` it says:

```text
src/Orders.elm:15:5: error E001
    add uses Terminal.writeLine
    expected needs with Terminal
    Add Terminal to this line, or do without Terminal.writeLine.
```

A function may leave `needs` out, and then nothing is compared. The `Task` in its type is always there.

## Status

- **Elm's own packages work unchanged:** core, json, bytes, url, parser, regex, html, random, time, file and http.
- **It runs on Linux** with .NET 10 or 11. Other systems are not tested.
- **There is no package to download yet.** `scripts/install.sh` makes it from this repository and installs it.
- **The compiler is written in Elm,** and made into a program through C by itself.

## What you can make

| You want | Command |
| --- | --- |
| A library for C# or F# | `dotelm build --out Shop.dll` |
| One file for a computer without .NET | `dotelm build --as exe` |
| A small one that starts at once | `dotelm build --as exe --aot` |
| A program with no .NET in it, on Linux; part of the library is missing there | `dotelm build --target c` |

[Getting started](docs/getting-started.md#which-way-fits) has a table of what to use for what, and
[targets.md](docs/targets.md) compares these four.

## Speed

Ten small programs, compared with C# ([running-speed.md](docs/running-speed.md)):

| Beside C# that | Elm |
| --- | --- |
| never changes its data | is as fast or faster in seven, and takes 1.4 to 3 times as long in three |
| changes its data in place | is faster in one, and takes 2 to 47 times as long in nine |

## Starting a project

- `dotelm new shop` makes a small program.
- `dotelm new tank --control` makes a program that controls equipment, with a pretend tank to try it on.

## Documentation

| Read | For |
| --- | --- |
| [Getting started](docs/getting-started.md) | Set up, prove a module, find a missing condition, build |
| [Library reference](docs/library/README.md) | Every module and function, with types and examples; also `dotelm docs` |
| [Commands](docs/commands.md) | Every command and its options |
| [Programs](docs/programs.md) | A whole small program: input, output, files and tests |
| [Web pages](docs/web.md) | A program that answers browsers: pages, forms and JSON |
| [The language](docs/language.md) | What source is accepted, and exactly what it means |
| [Grammar](docs/grammar.md) | The complete EBNF grammar of a source file, tied to the parser |
| [Control programs](docs/control.md) | Fixed scans, safe outputs on a fault, and a pretend machine to test against |
| [Modbus](docs/modbus.md) | Reading and writing devices over Modbus TCP |
| [Messages](docs/messages.md) | Reading and writing the bytes of a protocol, from a grammar |
| [Checks and proofs](docs/checks.md) | What each answer means and what it rests on |
| [Elm tests](docs/test.md) | Run unit, fuzz and snapshot tests with `dotelm test` |
| [Mutation testing](docs/mutate.md) | How strong your conditions are |
| [Answer and error codes](docs/codes.md) | Every code and its one meaning |
| [Editors](docs/editor.md) | Answers while you type, through the Language Server Protocol |
| [Tools for agents](docs/inspect.md) | MCP tools to look inside, run, check, prove and mutate a project |
| [Formatting](docs/format.md) | `dotelm format`: one layout for all Elm code |
| [Debugging](docs/debugging.md) | Breakpoints and faults at Elm source lines |
| [What a project becomes](docs/targets.md) | A program of its own or a part of a .NET one, and how to link libraries |
| [Elm in .NET](docs/dotnet.md) | Calling Elm from C# or F#, and building with MSBuild |
| [Calling .NET from Elm](docs/boundary.md) | A library around a NuGet package, from start to finish |
| [Packages](docs/packages.md) | `dotelm install`, and where Elm's packages differ from a browser |

## Licence

[Apache License 2.0](LICENSE). The Elm packages and tools of others that come with it keep their own licences, which
[THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) lists.

Maintainers start at [AGENTS.md](AGENTS.md) and [dev-docs/](dev-docs/plan.md).
