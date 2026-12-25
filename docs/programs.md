# Writing a program

This guide shows a whole program: it reads commands, decides, answers, and keeps what happened. Copy its shape.

A program has two kinds of module. Most only calculate: they decide what happens, and rules about them can be proved.
`Main` does the work outside: it reads, writes and waits.

## The decisions

`src/Visitors.elm` counts who is inside a building:

```elm
module Visitors exposing (Command(..), Visitors, command, inside, most, none, update)

{-| How many people are inside. Everything here only calculates.
-}


type Visitors
    = Visitors Int
invariant Visitors count -> count >= 0 && count <= 500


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

The `invariant` says what is true of every `Visitors`. The constructor isn't exposed, so no other module can make a
wrong one, and the check proves that `none` and `update` never do.

A decision that can be refused gives a `Maybe`, or a `Result` with the reason.

## The work outside

`src/Main.elm` keeps each command in a file before it answers. When the program starts again, it does the kept commands
again and is where it was:

```elm
module Main exposing (main)

import FileSystem
import Task exposing (Task)
import Terminal
import Visitors exposing (Visitors)


main : Terminal.Command
main =
    Terminal.command
        (FileSystem.readLines file
            |> Task.map (List.foldl again Visitors.none)
            |> Task.andThen answerLines
        )


file : String
file =
    "data/visitors"


{-| What a kept line did, it does again.
-}
again : String -> Visitors -> Visitors
again line visitors =
    Visitors.command line
        |> Maybe.andThen (\command -> Visitors.update command visitors)
        |> Maybe.withDefault visitors


answerLines : Visitors -> Task String Int
answerLines visitors =
    Terminal.readLine
        |> Task.andThen
            (\line ->
                case line of
                    Nothing ->
                        Task.succeed 0

                    Just text ->
                        answer text visitors |> Task.andThen answerLines
            )


{-| The line is kept before it is answered, so what was answered is never forgotten.
-}
answer : String -> Visitors -> Task String Visitors
answer line visitors =
    case Visitors.command line |> Maybe.andThen (\command -> Visitors.update command visitors) of
        Just next ->
            FileSystem.appendLine file line
                |> Task.andThen (\_ -> Terminal.write (String.fromInt (Visitors.inside next) ++ " inside\n"))
                |> Task.map (\_ -> next)

        Nothing ->
            Terminal.write "no\n"
                |> Task.map (\_ -> visitors)
```

- **`FileSystem.appendLine`** is done when the line is on the disk. A line that was cut off, because the program was
  stopped halfway, is left out by `readLines` and replaced by the next `appendLine`.
- **`FileSystem.write`** replaces a whole file. Whoever reads it gets the old text or the new, never half of it.
- **A failure ends the program,** with its message and exit code 1. To go on instead, use `Task.onError`.
- **A `Task` that calls itself** through `Task.andThen`, as `answerLines` does, can go on for ever.

Keep the commands, not the answers. A later version of the program can then work out more from them than this one does.

## The rules

`checks/VisitorsChecks.elm` says something about two decisions together:

```elm
module VisitorsChecks exposing (enteringThenLeavingIsNothing)

import Visitors exposing (Command(..), Visitors)


enteringThenLeavingIsNothing : Int -> Visitors -> Bool
enteringThenLeavingIsNothing count visitors =
    case Visitors.update (Enter count) visitors of
        Just more ->
            Visitors.update (Leave count) more == Just visitors

        Nothing ->
            True
```

A function in `checks/` that gives a `Bool` must give `True` for all its arguments. Where a rule belongs:

| What must hold | Where to write it |
| --- | --- |
| Of every value of a type | `invariant` after the type, which must not expose its constructors |
| Of what a function gives | `ensures`, before its body |
| Of what a function is given | `requires`, before its body; every caller is checked |
| Between several functions | a function in `checks/` that gives a `Bool` |
| For one example | a test in `tests/` |

`dotelm check --project .` tells for each rule how sure it is:

- **Proved:** it holds for every argument. Proved rules are only counted.
- **Tested but not proved:** it held for every case that was tried. Such a rule is worth having, and you're done with
  it.
  Only a release asks for more.
- **Not checked:** nothing ran for it. Write a test of what it says.
- **Broken:** it doesn't hold, and the answer gives arguments that show it.

These are often tested and not proved. Don't rewrite a program for them:

- **Rules about what is in a text,** or about `Float`.
- **Rules about a sum over a list,** or its length: it can pass the largest `Int`.
- **Rules about a whole list** that goes through `List.map`, `List.filter` or a fold.

`Int` has 64 bits, and a result beyond that is a fault, which a proof counts as broken. When a rule fails only for
enormous numbers, say how large a number can be: with a `requires`, or better with an `invariant`, as `count <= 500`
does above.

## The libraries

`dotelm inspect --project . look` lists every module, and `look '{"module":"FileSystem"}'` shows one. Apart from
`List`, `Dict`, `String` and the others of `elm/core`, these are for the work outside:

| Module | For |
| --- | --- |
| `Terminal` | arguments, lines from standard input, output and errors |
| `FileSystem` | files that are never half written |
| `Task` | one thing after another, and what to do when it fails |
| `Time`, `Process` | the time, and waiting |
| `Http` | requests to other computers |
| `Json.Decode`, `Json.Encode` | reading and writing JSON |

For settings, such as an address or a password, `main` can take a record: `main : Settings -> Task String ()`.
`dotelm run` fills it from `settings.json` beside `elm.json`, and from environment variables such as `SETTING_TCP_PORT`
for `tcpPort`.
