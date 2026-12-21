module Recursive exposing (..)


shifted : Int -> List Int -> Int
shifted d xs =
    requires d < 1000
    ensures result <= d
    case xs of
        [] ->
            d

        x :: rest ->
            shifted (d + 1) rest
