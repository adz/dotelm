module TextFile exposing (Error(..), describe, read)

{-| Text files, read by [Axial](https://github.com/adz/Axial). There is no .NET code in this library: its project file
only names the package.

@docs Error, describe, read

-}

import Task exposing (Task)


{-| What Axial can fail with, case by case. dotelm compares it with the type in .NET when it builds the library.
-}
type Error
    = FileNotFound String
    | DirectoryNotFound String
    | AlreadyExists String
    | Unauthorized (Maybe String) String
    | InvalidPath (Maybe String) String
    | PathTooLong (Maybe String) String
    | Io (Maybe String) String
    | Unsupported (Maybe String) String
    | Unexpected (Maybe String) String


{-| The whole text of a file.
-}
read : String -> Task Error String
read =
    dotnet Axial.FileSystem.FileSystem.readAllTextAsync


{-| The error in words, for whoever uses the program.
-}
describe : Error -> String
describe error =
    case error of
        FileNotFound path ->
            $"There is no file {path}."

        DirectoryNotFound path ->
            $"There is no folder for {path}."

        AlreadyExists path ->
            $"{path} is there already."

        Unauthorized path _ ->
            $"{named path} may not be read."

        InvalidPath path reason ->
            $"{named path} is not a path: {reason}"

        PathTooLong path _ ->
            $"{named path} is too long."

        Io path reason ->
            $"{named path} could not be read: {reason}"

        Unsupported path reason ->
            $"{named path} could not be read: {reason}"

        Unexpected path reason ->
            $"{named path} could not be read: {reason}"


named : Maybe String -> String
named =
    Maybe.withDefault "The file"
