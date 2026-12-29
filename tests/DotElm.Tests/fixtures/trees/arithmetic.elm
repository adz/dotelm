module Recursive exposing (Tree, insert)


type Tree =
    invariant t ->
        small t
    | E
    | T Tree Int Tree


small : Tree -> Bool
small t =
    case t of
        E ->
            True

        T l k r ->
            k + 1 > k && small l && small r


insert : Int -> Tree -> Tree
insert k t =
    requires k < 100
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
