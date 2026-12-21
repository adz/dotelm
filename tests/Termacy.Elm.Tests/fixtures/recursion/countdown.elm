module Recursive exposing (..)


countdown : Int -> Int
countdown n =
    ensures result == 0
    if n <= 0 then
        0

    else
        countdown (n - 1)
