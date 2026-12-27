module Provided exposing (Provided, read)

{-| What .NET provides, as the tool that starts the compiler lists it. Each line is a type with its class, a function
with its method, or an assembly that has some of these, which only the tool wants to know. The parts of a line have a
tab between them.
-}

import Checked exposing (TypeName)
import Dict exposing (Dict)
import Instructions exposing (Binding, Outside, Shape(..))
import Set exposing (Set)


{-| A program can be a value of the types in `runs`. `effects` has the functions that do more than work something out,
and what they do.
-}
type alias Provided =
    { outside : Outside, runs : Set TypeName, effects : Dict String (List String) }


read : String -> Result String Provided
read text =
    String.lines text
        |> List.filter ((/=) "")
        |> List.foldl (\line found -> Result.andThen (add line) found)
            (Ok { outside = { functions = Dict.empty, classes = Dict.empty, limited = Dict.empty }, runs = Set.empty, effects = Dict.empty })


add : String -> Provided -> Result String Provided
add line ({ outside, runs, effects } as before) =
    case String.split "\t" line of
        [ "type", package, name, class, use ] ->
            let
                known =
                    nameOf package name
            in
            Ok
                { before
                    | outside = { outside | classes = Dict.insert known class outside.classes }
                    , runs =
                        if use == "runs" then
                            Set.insert known runs

                        else
                            runs
                }

        [ "function", view, method, literal, place, needs, count, shapes ] ->
            case ( String.toInt count, shapesOf (String.words shapes) ) of
                ( Just own, Just (result :: parameters) ) ->
                    let
                        binding =
                            { method = method
                            , literal = listed literal |> List.head
                            , placed = place == "placed"
                            , needs = listed needs
                            , count = own
                            , parameters = parameters
                            , result = result
                            }
                    in
                    Ok { before | outside = { outside | functions = Dict.insert view binding outside.functions } }

                _ ->
                    Err line

        [ "limited", view, method, parameter ] ->
            Ok { before | outside = { outside | limited = Dict.insert view ( method, parameter ) outside.limited } }

        [ "effect", view, names ] ->
            Ok { before | effects = Dict.insert view (listed names) effects }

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


{-| A number is one of the method's own type parameters. Anything else is `(`, a class, the types that it is generic in,
and `)`.
-}
shapesOf : List String -> Maybe (List Shape)
shapesOf words =
    case List.foldl shape (Just [ { class = "", shapes = [] } ]) words of
        Just [ found ] ->
            Just (List.reverse found.shapes)

        _ ->
            Nothing


{-| A class whose types are still being read, from the last to the first.
-}
type alias Open =
    { class : String, shapes : List Shape }


{-| The classes that are open, the innermost first. Around them all is one without a name.
-}
shape : String -> Maybe (List Open) -> Maybe (List Open)
shape word open =
    case ( word, open ) of
        ( ")", Just (inner :: outer :: rest) ) ->
            Just ({ outer | shapes = Parts inner.class (List.reverse inner.shapes) :: outer.shapes } :: rest)

        ( _, Just (inner :: rest) ) ->
            case String.toInt word of
                Just number ->
                    Just ({ inner | shapes = Own number :: inner.shapes } :: rest)

                Nothing ->
                    Just ({ class = String.dropLeft 1 word, shapes = [] } :: inner :: rest)

        _ ->
            Nothing
