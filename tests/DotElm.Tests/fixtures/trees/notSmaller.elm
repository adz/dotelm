module Recursive exposing (Tree, insert)


type Tree =
    invariant t ->
        positive t
    | E
    | T Tree Int Tree


positive : Tree -> Bool
positive t =
    case t of
        E ->
            True

        T l k r ->
            k > 0 && positive l && positive (T E k r)


insert : Int -> Tree -> Tree
insert k t =
    requires k > 0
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
