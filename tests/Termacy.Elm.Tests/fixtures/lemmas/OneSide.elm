module Lemmas exposing (insertBelow)

import Bst exposing (Tree, allBelow)


insertBelow : Int -> Int -> Tree -> Bool
insertBelow b k t =
    not (allBelow b t && k < b) || allBelow b (Bst.insert k t)
