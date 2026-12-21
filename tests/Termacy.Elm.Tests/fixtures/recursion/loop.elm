module Recursive exposing (..)


loop : List Int -> Int
loop xs =
    ensures result > 0
    case xs of
        [] ->
            1

        x :: rest ->
            loop (x :: rest)
