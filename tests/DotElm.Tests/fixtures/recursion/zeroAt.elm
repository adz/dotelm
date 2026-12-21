module Recursive exposing (..)


zeroAt : Int -> Int
zeroAt n =
    ensures result == 0
    if n == 0 then
        0

    else
        zeroAt (n - 1)
