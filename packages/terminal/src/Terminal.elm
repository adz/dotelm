foreign module Terminal exposing (Command, arguments, command, readAll, readLine, write, writeError, writeLine)

{-| Programs on the command line: their arguments, input and output.
-}

import Task exposing (Task)


type Command


{-| Run a description of work; its result is the exit code. An I/O error writes
its message to standard error and exits with 1. A closed output pipe exits quietly.
-}
command : Task String Int -> Command
command =
    pure


{-| Arguments after the executable name, unchanged.
-}
arguments : Task String (List String)


{-| Ask for just one line, without its newline. Nothing means end of input.
-}
readLine : Task String (Maybe String)


{-| Buffer all remaining input. Only use this for finite input.
-}
readAll : Task String String


{-| Writes just this text. There is no line break after it.
-}
write : String -> Task String ()


{-| Writes a line, and the line break after it.
-}
writeLine : String -> Task String ()


writeError : String -> Task String ()
