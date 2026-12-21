module Properties exposing (..)


firstPositive : List Int -> Bool
firstPositive xs =
    case xs of
        [] ->
            True

        y :: _ ->
            y > 0
