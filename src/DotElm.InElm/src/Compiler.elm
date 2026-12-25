module Compiler exposing (compiled)

{-| From the texts of a project to a program in C.
-}

import Catalog exposing (Catalog)
import Checked exposing (GlobalName, Type(..))
import Core exposing (Module)
import Dict exposing (Dict)
import Flattening
import Inlining
import Joining
import Native
import NativeLibrary
import Project
import Reports exposing (Diagnostic)
import Shortcuts


{-| `wanted` has the full name of the function that the part written by hand calls as `MAIN`, and after it those that
work in memory of their own. A file has its path and its text. The answer says whether it is a program or what is
wrong.
-}
compiled : String -> List ( String, String ) -> List ( String, String ) -> ( Bool, String )
compiled wanted libraries files =
    case Catalog.read (Dict.fromList libraries) of
        Err fault ->
            ( False, fault )

        Ok catalog ->
            case files |> List.map written |> Project.cores { isLibrary = False, lastCounts = False } catalog of
                Err ( errors, faults ) ->
                    ( False, List.map shown errors ++ faults |> String.join "\n" )

                Ok modules ->
                    case program (String.words wanted |> List.map named) catalog modules of
                        Ok text ->
                            ( True, text )

                        Err faults ->
                            ( False, String.join "\n" faults )


program : List GlobalName -> Catalog -> List Module -> Result (List String) String
program wanted catalog modules =
    let
        library =
            NativeLibrary.inElm
                |> List.map (\name -> ( "Elm.Kernel.String." ++ name, named ("NativeText." ++ name) ))
                |> Dict.fromList

        short =
            modules
                |> Joining.join NativeLibrary.forShorter
                |> Shortcuts.shorten NativeLibrary.forShorter
                |> Inlining.inline

        request =
            { roots = wanted |> List.take 1 |> List.map (\name -> ( name, "MAIN" ))
            , library = library
            , areas = List.drop 1 wanted
            }
    in
    wanted
        ++ Dict.values library
        |> Flattening.flatten short catalog.contents (arities short)
        |> Native.write request


{-| How many arguments each function from outside Elm takes, by its type.
-}
arities : List Module -> Dict String Int
arities modules =
    modules
        |> List.concatMap (.externals >> Dict.toList)
        |> List.map (Tuple.mapSecond (.body >> arrows))
        |> Dict.fromList


arrows : Type -> Int
arrows kind =
    case kind of
        Function _ result ->
            1 + arrows result

        _ ->
            0


{-| A module has the name that its path says, after the last folder called `src`.
-}
written : ( String, String ) -> Project.Written
written ( path, text ) =
    let
        folders =
            String.dropRight 4 path |> String.split "/"

        name =
            folders
                |> List.foldl
                    (\folder found ->
                        if folder == "src" then
                            []

                        else
                            folder :: found
                    )
                    []
                |> List.reverse
    in
    { name = name, path = path, text = text }


named : String -> GlobalName
named text =
    case String.split "." text |> List.reverse of
        name :: home ->
            { home = { package = "app", name = List.reverse home }, name = name }

        [] ->
            { home = { package = "app", name = [] }, name = text }


shown : Diagnostic -> String
shown error =
    error.id ++ ": " ++ error.code ++ ": expected " ++ error.expected ++ "; found " ++ error.found ++ ". " ++ error.hint
