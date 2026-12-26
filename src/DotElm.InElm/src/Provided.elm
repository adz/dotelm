module Provided exposing (Provided, read)

{-| What .NET provides, as the tool that starts the compiler lists it. Each line is a type with its class, a function
with its method, or an assembly that has some of these, which only the tool wants to know. The parts of a line have a
tab between them.
-}

import Checked exposing (TypeName)
import Dict
import Instructions exposing (Binding, Outside, Shape(..))
import Set exposing (Set)


{-| A program can be a value of the types in `runs`.
-}
type alias Provided =
    { outside : Outside, runs : Set TypeName }


read : String -> Result String Provided
read text =
    String.lines text
        |> List.filter ((/=) "")
        |> List.foldl (\line found -> Result.andThen (add line) found)
            (Ok { outside = { functions = Dict.empty, classes = Dict.empty }, runs = Set.empty })


add : String -> Provided -> Result String Provided
add line ({ outside, runs } as before) =
    case String.split "\t" line of
        [ "type", package, name, class, use ] ->
            let
                known =
                    nameOf package name
            in
            Ok
                { outside = { outside | classes = Dict.insert known class outside.classes }
                , runs =
                    if use == "runs" then
                        Set.insert known runs

                    else
                        runs
                }

        [ "function", view, method, literal, place, needs, shapes ] ->
            case shapesOf (String.words shapes) of
                Just (result :: parameters) ->
                    let
                        binding =
                            { method = method
                            , literal = listed literal |> List.head
                            , placed = place == "placed"
                            , needs = listed needs
                            , parameters = parameters
                            , result = result
                            }
                    in
                    Ok { before | outside = { outside | functions = Dict.insert view binding outside.functions } }

                _ ->
                    Err line

        [ "assembly", _ ] ->
            Ok before

        _ ->
            Err line


listed : String -> List String
listed text =
    if text == "" then
        []

    else
        String.split ";" text


nameOf : String -> String -> TypeName
nameOf package text =
    case String.split "." text |> List.reverse of
        name :: home ->
            ( ( package, List.reverse home ), name )

        [] ->
            ( ( package, [] ), text )


{-| A number is one of the method's own type parameters. Anything else is `(`, the types that it is generic in, and `)`.
-}
shapesOf : List String -> Maybe (List Shape)
shapesOf words =
    case List.foldl shape (Just [ [] ]) words of
        Just [ found ] ->
            Just (List.reverse found)

        _ ->
            Nothing


{-| The lists that are open, the innermost first, each from its last shape to its first.
-}
shape : String -> Maybe (List (List Shape)) -> Maybe (List (List Shape))
shape word open =
    case ( word, open ) of
        ( "(", Just lists ) ->
            Just ([] :: lists)

        ( ")", Just (inner :: outer :: rest) ) ->
            Just ((Parts (List.reverse inner) :: outer) :: rest)

        ( _, Just (inner :: rest) ) ->
            String.toInt word |> Maybe.map (\number -> (Own number :: inner) :: rest)

        _ ->
            Nothing
