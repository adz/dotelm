module Hiding exposing (Hidden, hide, show)

{-| Texts with values in them, kept from a formatter that only knows standard Elm. Each one becomes an ordinary text for
as long as the formatter works, and comes back as it was written.
-}

import Lexing exposing (Kind(..), Token(..))


type alias Hidden =
    { text : String, texts : List ( String, String ) }


{-| `start` is where the text being read began, and `depth` counts the texts around a place.
-}
type alias Reading =
    { depth : Int, start : Int, found : List ( Int, Int ) }


hide : String -> Hidden
hide source =
    if String.contains "$\"" source then
        let
            places =
                Lexing.scan source
                    |> Tuple.first
                    |> List.foldl read { depth = 0, start = 0, found = [] }
                    |> .found
                    |> List.reverse

            prefix =
                freshPrefix source "DOTELM_TEXT_"

            texts =
                places
                    |> List.indexedMap
                        (\index ( start, end ) ->
                            ( "\"" ++ prefix ++ String.fromInt index ++ "_\"", String.slice start end source )
                        )
        in
        { text = replaced source 0 places texts [], texts = texts }

    else
        { text = source, texts = [] }


read : Token -> Reading -> Reading
read (Token kind written start _ _ end _ _) reading =
    let
        isFirst =
            String.startsWith "$" written

        depth =
            if isFirst then
                reading.depth + 1

            else
                reading.depth

        from =
            if isFirst && reading.depth == 0 then
                start

            else
                reading.start
    in
    if kind /= Piece then
        reading

    else if not (String.endsWith "\"" written) then
        { reading | depth = depth, start = from }

    else if depth == 1 then
        { depth = 0, start = from, found = ( from, end ) :: reading.found }

    else
        { reading | depth = depth - 1, start = from }


replaced : String -> Int -> List ( Int, Int ) -> List ( String, String ) -> List String -> String
replaced source from places texts done =
    case ( places, texts ) of
        ( ( start, end ) :: laterPlaces, ( name, _ ) :: laterTexts ) ->
            replaced source end laterPlaces laterTexts (name :: String.slice from start source :: done)

        _ ->
            (String.dropLeft from source :: done) |> List.reverse |> String.concat


{-| Puts the texts back. The answer is an error when the formatter lost one or wrote it twice.
-}
show : List ( String, String ) -> String -> Result String String
show texts formatted =
    texts |> List.foldl (\text -> Result.andThen (showOne text)) (Ok formatted)


showOne : ( String, String ) -> String -> Result String String
showOne ( name, written ) formatted =
    case String.split name formatted of
        [ before, after ] ->
            Ok (before ++ written ++ after)

        _ ->
            Err "elm-format lost a text with values"


freshPrefix : String -> String -> String
freshPrefix source prefix =
    if String.contains prefix source then
        freshPrefix source (prefix ++ "X_")

    else
        prefix
