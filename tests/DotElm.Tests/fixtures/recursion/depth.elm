module Recursive exposing (..)


type Comment
    = Leaf String
    | Reply String Comment


depth : Comment -> Int
depth comment =
    ensures result >= 1
    case comment of
        Leaf _ ->
            1

        Reply _ parent ->
            1 + depth parent
