module Compiler exposing (compiled)

{-| From the texts of a project to a program: in C, or as the text of a .NET assembly.
-}

import Catalog exposing (Catalog)
import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Classes
import Core exposing (Definition, Expr(..), Module)
import Dict exposing (Dict)
import Finishing
import Flattening
import Inlining
import Instructions
import Joining
import Native
import NativeLibrary
import Project
import Provided exposing (Provided)
import Reports exposing (Diagnostic)
import Set exposing (Set)
import Shortcuts


{-| For a program in C, `wanted` has the full name of the function that the part written by hand calls as `MAIN`, and
after it those that work in memory of their own. For .NET it is `dotnet` with the name of the program's value, or
`dotnet` alone when other .NET code calls all that the modules expose. The libraries then have a file `provided`.

A file has its path and its text. The answer says whether it is a program or what is wrong.

-}
compiled : String -> List ( String, String ) -> List ( String, String ) -> ( Bool, String )
compiled wanted libraries files =
    case Catalog.read (Dict.fromList libraries) of
        Err fault ->
            ( False, fault )

        Ok catalog ->
            let
                sources =
                    List.map written files
            in
            case Project.cores { isLibrary = False, lastCounts = False } catalog sources of
                Err ( errors, faults ) ->
                    ( False, List.map shown errors ++ faults |> String.join "\n" )

                Ok modules ->
                    let
                        project =
                            { catalog = catalog, paths = pathsOf catalog sources, modules = modules }
                    in
                    case made (String.words wanted) (Dict.fromList libraries) project of
                        Ok text ->
                            ( True, text )

                        Err faults ->
                            ( False, String.join "\n" faults )


{-| A project without errors. `paths` says where the source of each module is.
-}
type alias Project =
    { catalog : Catalog, paths : Dict ( String, List String ) String, modules : List Module }


pathsOf : Catalog -> List Project.Written -> Dict ( String, List String ) String
pathsOf catalog sources =
    let
        ofLibraries =
            Dict.values catalog.packages
                |> List.concatMap (.sources >> Dict.values)
                |> List.map (\{ home, path } -> ( ( home.package, home.name ), String.replace "builtin/" "" path ))
    in
    ofLibraries ++ List.map (\{ name, path } -> ( ( "app", name ), path )) sources |> Dict.fromList


made : List String -> Dict String String -> Project -> Result (List String) String
made wanted libraries project =
    case wanted of
        "dotnet" :: main ->
            Dict.get "provided" libraries
                |> Maybe.withDefault ""
                |> Provided.read
                |> Result.mapError List.singleton
                |> Result.andThen (assembly project (List.map named main |> List.head))

        _ ->
            inC (List.map named wanted) project


shorter : Set String -> List Module -> List Module
shorter implemented modules =
    modules |> Joining.join implemented |> Shortcuts.shorten implemented |> Inlining.inline


assembly : Project -> Maybe GlobalName -> Provided -> Result (List String) String
assembly { catalog, paths, modules } main { outside, runs } =
    let
        short =
            shorter (Dict.keys outside.functions |> Set.fromList) modules

        definitions =
            short
                |> List.concatMap (.definitions >> List.concatMap Tuple.second)
                |> List.map (\definition -> ( typeName definition.name, definition ))
                |> Dict.fromList

        published { home, exports } =
            Set.toList exports
                |> List.map (\name -> { home = home, name = name })
                |> List.filterMap (\name -> Dict.get (typeName name) definitions)

        offered =
            short |> List.filter (\{ home } -> home.package == "app") |> List.concatMap published

        roots =
            if main == Nothing then
                List.map .name offered

            else
                []

        started =
            offered |> List.filter (\{ name } -> Just name == main) |> List.head

        wanted =
            roots ++ (started |> Maybe.map (.name >> List.singleton) |> Maybe.withDefault [])

        externals =
            short |> List.foldl (\item found -> Dict.union item.externals found) Dict.empty

        arity view { body } =
            Dict.get view outside.functions
                |> Maybe.map (\binding -> Instructions.arity binding body)
                |> Maybe.withDefault (arrows body)

        homes =
            short
                |> List.map (\{ home, sites } -> ( ( home.package, home.name ), sites ))
                |> Dict.fromList
                |> Dict.map (\home sites -> { path = Dict.get home paths |> Maybe.withDefault "", sites = sites })

        flat =
            Flattening.flatten short catalog.contents (Dict.map arity externals) wanted
                |> Finishing.finish (Dict.keys outside.classes |> Set.fromList) wanted
    in
    if main /= Nothing && not (started |> Maybe.map (canRun runs) |> Maybe.withDefault False) then
        Err [ "The program has no such value that runs." ]

    else
        flat
            |> Classes.write
                { roots = roots, main = started |> Maybe.map (\{ name, quantified } -> ( name, quantified )) }
                outside
                externals
                homes


canRun : Set TypeName -> Definition -> Bool
canRun runs { body } =
    case body of
        Expr (Named name _) _ _ ->
            Set.member (typeName name) runs

        _ ->
            False


inC : List GlobalName -> Project -> Result (List String) String
inC wanted { catalog, modules } =
    let
        library =
            NativeLibrary.inElm
                |> List.map (\name -> ( "Elm.Kernel.String." ++ name, named ("NativeText." ++ name) ))
                |> Dict.fromList

        short =
            shorter NativeLibrary.forShorter modules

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
