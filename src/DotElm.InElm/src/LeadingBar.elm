module LeadingBar exposing (find)

{-| The `|` that can stand before the first case of a type, as in F#. It is no part of the tree, because it means
nothing.
-}

import Lexing exposing (Comment(..))


{-| Its place between two others, of which the second is where the first case begins.
-}
find : String -> List Comment -> Int -> Int -> Maybe Int
find text comments from to =
    case comments of
        (Comment _ _ start _ _ end _ _) :: rest ->
            if end <= from then
                find text rest from to

            else if start >= to then
                find text [] from to

            else
                case find text [] from start of
                    Just place ->
                        Just place

                    Nothing ->
                        find text rest end to

        [] ->
            text
                |> String.slice from to
                |> String.indexes "|"
                |> List.head
                |> Maybe.map ((+) from)
