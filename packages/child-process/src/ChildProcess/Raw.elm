foreign module ChildProcess.Raw exposing (launch, run, textOf, thisProgram, whileRunning)

{-| What the system does.
-}

import Bytes exposing (Bytes)
import Task exposing (Task)


{-| The program and its arguments, its folder, its environment, its input, and six limits: how long the program may
take, how long everything may take, how many bytes of the output and of the errors to keep, and how many of each may
come at most. A limit of -1 is none. The environment has `NAME=value` for what is set and `NAME` for what is taken away.

It gives the exit code, and the bytes of the output and of the errors with whether some were left out. A failure is the
name of a case of `ChildProcess.Error`, and the reason or channel.

-}
run :
    List String
    -> Maybe String
    -> List String
    -> Bytes
    -> List Int
    -> Task ( String, String ) ( Int, ( Bytes, Bool ), ( Bytes, Bool ) )


{-| The program and its arguments, its folder and its environment, as for `run`.
-}
launch : List String -> Maybe String -> List String -> Task ( String, String ) ()


thisProgram : Task ( String, String ) String


{-| The same, the files for its output and for its errors, and the work to do meanwhile.
-}
whileRunning :
    List String
    -> Maybe String
    -> List String
    -> Maybe String
    -> Maybe String
    -> Task ( String, String ) value
    -> Task ( String, String ) value


{-| What is no UTF-8 becomes the replacement character.
-}
textOf : Bytes -> String
textOf =
    pure "Nobody writes to the memory of Bytes after it is made"
