module Recursive exposing (..)


type Tree
    = Leaf
    | Node Tree Int Tree


lowest : Tree -> Int
lowest t =
    ensures result <= 0
    case t of
        Leaf ->
            0

        Node l v r ->
            min v (min (lowest l) (lowest r))
