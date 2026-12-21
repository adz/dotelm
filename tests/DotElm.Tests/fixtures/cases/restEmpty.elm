module Properties exposing (..)


restEmpty : List Int -> Bool
restEmpty xs =
    case xs of
        [] ->
            True

        _ :: rest ->
            rest == []
