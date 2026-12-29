module Bst exposing (Tree, allAbove, allBelow, insert)


type Tree =
    invariant t ->
        bst t
    | E
    | T Tree Int Tree


bst : Tree -> Bool
bst t =
    case t of
        E ->
            True

        T l k r ->
            bst l && bst r && allBelow k l && allAbove k r


allBelow : Int -> Tree -> Bool
allBelow b t =
    case t of
        E ->
            True

        T l k r ->
            k < b && allBelow b l && allBelow b r


allAbove : Int -> Tree -> Bool
allAbove b t =
    case t of
        E ->
            True

        T l k r ->
            k > b && allAbove b l && allAbove b r


insert : Int -> Tree -> Tree
insert k t =
    case t of
        E ->
            T E k E

        T l k2 r ->
            if k < k2 then
                T (insert k l) k2 r

            else if k > k2 then
                T l k2 (insert k r)

            else
                t
