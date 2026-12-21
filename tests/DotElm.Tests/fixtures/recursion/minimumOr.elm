module Recursive exposing (..)


minimumOr : Int -> List Int -> Int
minimumOr d xs =
    ensures result <= d
    case xs of
        [] ->
            d

        x :: rest ->
            min x (minimumOr d rest)
