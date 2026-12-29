module Storage exposing (Storage, real)

{-| Files, as this library offers them. `Files` is written by `dotelm bind` and stays inside the library, so a program
sees only this record, and a test can give it another.
-}

import Files
import Task exposing (Task)


{-| Reading, writing and listing files. A failure is said in words.
-}
type alias Storage =
    { read : String -> Task String String
    , write : String -> String -> Task String ()
    , list : String -> Task String (List String)
    }


{-| The files of this computer.
-}
real : Storage
real =
    needs Files
    { read = \path -> Files.readText path |> Task.mapError describe
    , write = \path text -> Files.writeText path (Just text) |> Task.mapError describe
    , list = \folder -> Files.files folder |> Task.mapError describe
    }


describe : Files.Failure -> String
describe failure =
    Files.failureName failure ++ ": " ++ Files.failureMessage failure
