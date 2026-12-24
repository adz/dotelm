module Json exposing (Json(..), field, read, texts)

{-| Reads as much of JSON as an elm.json needs. Text that is not JSON gives nothing.
-}


{-| `Plain` is a number, true, false or null, as it was written.
-}
type Json
    = Text String
    | Items (List Json)
    | Fields (List ( String, Json ))
    | Plain String


read : String -> Maybe Json
read text =
    case text |> String.toList |> spaces |> value of
        Just ( found, rest ) ->
            if List.isEmpty (spaces rest) then
                Just found

            else
                Nothing

        Nothing ->
            Nothing


field : String -> Json -> Maybe Json
field name json =
    case json of
        Fields fields ->
            fields |> List.filter (\( key, _ ) -> key == name) |> List.head |> Maybe.map Tuple.second

        _ ->
            Nothing


{-| Every text in a value, however deep.
-}
texts : Json -> List String
texts json =
    case json of
        Text text ->
            [ text ]

        Items items ->
            items |> List.concatMap texts

        Fields fields ->
            fields |> List.concatMap (Tuple.second >> texts)

        Plain _ ->
            []


type alias Read found =
    Maybe ( found, List Char )


spaces : List Char -> List Char
spaces letters =
    case letters of
        letter :: rest ->
            if letter == ' ' || letter == '\n' || letter == '\t' || letter == '\u{000D}' then
                spaces rest

            else
                letters

        [] ->
            []


value : List Char -> Read Json
value letters =
    case letters of
        '"' :: rest ->
            quoted [] rest |> Maybe.map (Tuple.mapFirst Text)

        '[' :: rest ->
            case spaces rest of
                ']' :: after ->
                    Just ( Items [], after )

                first ->
                    several ']' value [] first |> Maybe.map (Tuple.mapFirst Items)

        '{' :: rest ->
            case spaces rest of
                '}' :: after ->
                    Just ( Fields [], after )

                first ->
                    several '}' pair [] first |> Maybe.map (Tuple.mapFirst Fields)

        _ ->
            plain [] letters


several : Char -> (List Char -> Read item) -> List item -> List Char -> Read (List item)
several end one found letters =
    case letters |> spaces |> one of
        Just ( item, rest ) ->
            case spaces rest of
                ',' :: after ->
                    several end one (item :: found) after

                other :: after ->
                    if other == end then
                        Just ( List.reverse (item :: found), after )

                    else
                        Nothing

                [] ->
                    Nothing

        Nothing ->
            Nothing


pair : List Char -> Read ( String, Json )
pair letters =
    case letters of
        '"' :: rest ->
            case quoted [] rest of
                Just ( name, after ) ->
                    case spaces after of
                        ':' :: content ->
                            content |> spaces |> value |> Maybe.map (Tuple.mapFirst (Tuple.pair name))

                        _ ->
                            Nothing

                Nothing ->
                    Nothing

        _ ->
            Nothing


{-| An escaped letter other than a control one keeps its backslash: no name in an elm.json has one.
-}
quoted : List Char -> List Char -> Read String
quoted found letters =
    case letters of
        '"' :: rest ->
            Just ( found |> List.reverse |> String.fromList, rest )

        '\\' :: letter :: rest ->
            quoted (letter :: '\\' :: found) rest

        letter :: rest ->
            quoted (letter :: found) rest

        [] ->
            Nothing


plain : List Char -> List Char -> Read Json
plain found letters =
    let
        done =
            if List.isEmpty found then
                Nothing

            else
                Just ( found |> List.reverse |> String.fromList |> Plain, letters )
    in
    case letters of
        letter :: rest ->
            if Char.isAlphaNum letter || letter == '.' || letter == '-' || letter == '+' then
                plain (letter :: found) rest

            else
                done

        [] ->
            done
