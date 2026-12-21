module Properties exposing (..)


headConsistent : List Int -> Bool
headConsistent xs =
    case xs of
        [] ->
            True

        y :: _ ->
            List.head xs == Just y
