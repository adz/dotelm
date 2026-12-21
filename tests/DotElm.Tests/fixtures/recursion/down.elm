module Recursive exposing (..)


down : Int -> List Int -> Int
down n xs =
    requires n > 0
    ensures result > 0
    case xs of
        [] ->
            n

        x :: rest ->
            down (n - 1) rest
