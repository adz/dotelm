module Recursive exposing (..)


ping : List Int -> Int
ping xs =
    ensures result > 0
    case xs of
        [] ->
            1

        x :: rest ->
            pong rest


pong : List Int -> Int
pong xs =
    ping (0 :: xs)
