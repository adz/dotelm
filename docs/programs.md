# Writing a program

This guide shows a whole program: it reads commands, decides, and answers. Take its shape, and only what your own
program needs.

Write the program first and get it to run. Then add the tests that matter most.

A program has two kinds of module:

- **Most only calculate.** They decide what happens, and are easy to test.
- **`Main` does the work outside.** It reads, writes and waits.

## The decisions

`src/Visitors.elm` counts who is inside a building:

```elm
module Visitors exposing (Command(..), Visitors, command, inside, most, none, update)

{-| How many people are inside. Everything here only calculates.
-}


type Visitors
    = Visitors Int


type Command
    = Enter Int
    | Leave Int


most : Int
most =
    500


none : Visitors
none =
    Visitors 0


inside : Visitors -> Int
inside (Visitors count) =
    count


{-| `Nothing` when a line is no command.
-}
command : String -> Maybe Command
command line =
    case String.words line |> List.map String.toInt of
        [ _, Just count ] ->
            if count < 1 || count > most then
                Nothing

            else if String.startsWith "enter " line then
                Just (Enter count)

            else if String.startsWith "leave " line then
                Just (Leave count)

            else
                Nothing

        _ ->
            Nothing


{-| `Nothing` when it can't be: nobody is let in beyond the most, and nobody leaves who isn't there.
-}
update : Command -> Visitors -> Maybe Visitors
update what (Visitors count) =
    case what of
        Enter more ->
            if more >= 1 && more <= most - count then
                Just (Visitors (count + more))

            else
                Nothing

        Leave fewer ->
            if fewer >= 1 && fewer <= count then
                Just (Visitors (count - fewer))

            else
                Nothing
```

The constructor of `Visitors` isn't exposed, so no other module can make a wrong one.

A decision that can be refused gives a `Maybe`, or a `Result` with the reason.

## The work outside

`src/Main.elm` reads a line, answers it, and goes on with what came out:

```elm
module Main exposing (main)

import Task exposing (Task)
import Terminal
import Visitors exposing (Visitors)


main : Terminal.Command
main =
    needs Terminal
    Terminal.command (answerLines Visitors.none)


answerLines : Visitors -> Task String Int
answerLines visitors =
    do
        line <- Terminal.readLine
        case line of
            Nothing ->
                Task.succeed 0

            Just text ->
                do
                    next <- answer text visitors
                    answerLines next


answer : String -> Visitors -> Task String Visitors
answer line visitors =
    case Visitors.command line |> Maybe.andThen (\command -> Visitors.update command visitors) of
        Just next ->
            do
                Terminal.writeLine $"{Visitors.inside next} inside"
                Task.succeed next

        Nothing ->
            do
                Terminal.writeLine "no"
                Task.succeed visitors
```

- **`do` begins steps,** one to a line. `<-` names what a step gives, and the last line is the value of the whole
  ([language.md](language.md#steps)).
- **A `Task` that calls itself** as its last step, as `answerLines` does, can go on for ever.
- **A failure ends the program,** with its message and exit code 1. To go on instead, use `Task.onError`.
- **A program that cannot go on,** as at a `Debug.todo`, says why and where, and ends with exit code 3. Nothing in the
  program can catch that. The reasons are in [codes.md](codes.md).

## The tests

`tests/VisitorsTests.elm` gives examples of what must happen:

```elm
module VisitorsTests exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Visitors exposing (Command(..))


suite : Test
suite =
    describe "Visitors"
        [ test "nobody leaves who isn't there" <|
            \_ ->
                Visitors.update (Leave 1) Visitors.none
                    |> Expect.equal Nothing
        , test "those who enter are inside" <|
            \_ ->
                Visitors.update (Enter 3) Visitors.none
                    |> Maybe.map Visitors.inside
                    |> Expect.equal (Just 3)
        ]
```

`dotelm test --project .` compiles the program and runs them. A `Task` can be tested too, in a simulated computer whose
power goes off: [test.md](test.md#tests-of-tasks). `Int` has 64 bits, and a result beyond that is a fault.

## Keeping what happened

This is for a program that must know what it knew before it was stopped. Leave it out when nobody asked for that: old
data then only surprises. It needs a package: `dotelm install dotelm/filesystem`. `src/Kept.elm` keeps the commands in a
file:

```elm
module Kept exposing (keep, start)

import FileSystem
import Files
import Task exposing (Task)
import Visitors exposing (Visitors)


file : String
file =
    "data/visitors"


{-| Where the program was when it stopped: what the kept lines did, they do again.
-}
start : Task String Visitors
start =
    needs FileSystem
    Files.readLines file
        |> Task.map (List.foldl again Visitors.none)
        |> Task.mapError FileSystem.describe


again : String -> Visitors -> Visitors
again line visitors =
    Visitors.command line
        |> Maybe.andThen (\command -> Visitors.update command visitors)
        |> Maybe.withDefault visitors


keep : String -> Task String ()
keep line =
    needs FileSystem
    Files.appendLine file line |> Task.mapError FileSystem.describe
```

`main` then begins with what was kept, as `Kept.start |> Task.andThen answerLines`, and its second line becomes
`needs FileSystem, Terminal`: what the whole program can do to the world outside. And `answer` keeps a command
before it answers, so that nothing that was answered is forgotten:

```elm
            do
                Kept.keep line
                Terminal.writeLine $"{Visitors.inside next} inside"
                Task.succeed next
```

Does it really keep its word when the power goes off? `dotelm install dotelm/simulate` gives a simulated computer to try
that in. `tests/KeptTests.elm`:

```elm
module KeptTests exposing (suite)

import Kept
import Simulate
import Task exposing (Task)
import Test exposing (Test)
import Visitors


suite : Test
suite =
    Simulate.test "whoever was let in is still known after a power cut" <|
        do
            letIn <- Simulate.powerCutDuring [ enter 3, enter 4, enter 5 ]
            visitors <- Kept.start
            Simulate.check "somebody was forgotten"
                (Visitors.inside visitors >= List.sum letIn)


enter : Int -> Task String Int
enter count =
    do
        Kept.keep $"enter {count}"
        Task.succeed count
```

- **`powerCutDuring`** does these one after another, until the power goes off somewhere in between. It gives what was
  finished before that.
- **The test runs 200 times,** each time with another moment for the power cut.
- **`>=` and not `==`:** the last command may be on the disk although nobody was told so yet.

What the parts of `Files` promise:

- **`Files.appendLine`** is done when the line is on the disk. A line that was cut off, because the program was
  stopped halfway, is left out by `readLines` and replaced by the next `appendLine`.
- **`Files.writeAllTextAtomic`** replaces a whole file. Whoever reads it gets the old text or the new, never half of it.
- **Keep the commands, not the answers.** A later version of the program can then work out more from them.

## The libraries

`dotelm docs` lists every module, and `dotelm docs FileSystem` shows one, with the command that adds its package to the
project. The [library reference](library/README.md) has the same as pages. Apart from `List`, `Dict`, `String` and the
others of `elm/core`, these are used most:

| Module | For |
| --- | --- |
| `FlatArray` | an array in one block, for many changes one after another; `Array` when old versions are kept |
| `Terminal` | arguments, lines from standard input, output and errors |
| `Files` | files that are never half written, lines that are kept, locks between programs |
| `FileSystem` | reading, writing, moving and deleting files, as text or bytes, folders, and what each failure means |
| `ChildProcess` | starting other programs, with limits on time and output or beside this one, and never through a shell |
| `Web` | a web server: pages, forms and JSON ([web.md](web.md)) |
| `Connection` | bytes over TCP, for a protocol of your own |
| `Control`, `Modbus` | programs for equipment; `dotelm new NAME --template control_example` makes one |
| `Task` | one thing after another, and what to do when it fails |
| `Time`, `Process` | the time, and waiting |
| `Http` | requests to other computers |
| `Schema` | one description of a type that reads and writes it as JSON, and gives a JSON Schema |
| `Json` | functions that read a type from JSON and write it, from a line `deriving Json` in the type |
| `Derive` | what a library sees of a type that it writes code for |
| `Json.Decode`, `Json.Encode` | reading and writing JSON by hand |
| `Parser`, `Regex` | taking a text apart |

## Settings

For settings, such as an address or a password, `main` can take a record: `main : Settings -> Task String ()`. It is
filled from:

- `settings.json`, beside `elm.json` with `dotelm run`, and beside the program itself when `dotelm build --as exe` made
  it
- environment variables, such as `SETTING_TCP_PORT` for `tcpPort`, which win over the file

## Giving it to others

`dotelm build --project . --as exe --out visitors` makes one file that runs on a computer without dotelm and without
.NET. `dotelm build --help` has the other ways.
