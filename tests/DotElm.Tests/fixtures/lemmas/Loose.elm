module Lemmas exposing (insertAbove, insertBelow)

import Bst exposing (Tree, allAbove, allBelow)


insertBelow : Int -> Int -> Tree -> Bool
insertBelow b k t =
    not (allBelow b t && k <= b) || allBelow b (Bst.insert k t)


insertAbove : Int -> Int -> Tree -> Bool
insertAbove b k t =
    not (allAbove b t && k > b) || allAbove b (Bst.insert k t)
