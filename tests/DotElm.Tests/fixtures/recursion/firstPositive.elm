module Recursive exposing (..)


firstPositive : List Int -> Int
firstPositive xs =
    ensures result > 0
    case xs of
        [] ->
            1

        x :: rest ->
            if x > 0 then
                x

            else
                firstPositive rest
