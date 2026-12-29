module CheckedPrograms exposing (catalog, errors)

{-| Checks many small programs beside one reading of the libraries.

A text of files has `\u{001E}` after each file, and `\u{001F}` between its path and what is in it.

-}

import Catalog exposing (Catalog)
import Dict
import Project
import Told


catalog : String -> Result String Catalog
catalog text =
    files text |> Dict.fromList |> Catalog.read


errors : Result String Catalog -> String -> String
errors read text =
    case read of
        Err fault ->
            fault

        Ok found ->
            files text
                |> List.map written
                |> Project.mistakes { isLibrary = False, asksLines = False, lastCounts = False, listed = Nothing } found
                |> Told.lines


files : String -> List ( String, String )
files text =
    text |> String.split "\u{001E}" |> List.filterMap file


file : String -> Maybe ( String, String )
file text =
    case String.split "\u{001F}" text of
        [ path, inside ] ->
            Just ( path, inside )

        _ ->
            Nothing


written : ( String, String ) -> Project.Written
written ( path, text ) =
    { name = path |> String.dropRight 4 |> String.split "/", path = path, text = text }
