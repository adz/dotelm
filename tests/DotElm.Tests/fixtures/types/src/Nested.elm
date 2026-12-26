module Nested exposing (work)

{-| Types that hold a larger one of their own kind, so that no list of all the types in the program ends.
-}


type Nested a
    = Empty
    | Layer a (Nested ( a, a ))


push : a -> Nested a -> Nested a
push item nested =
    case nested of
        Empty ->
            Layer item Empty

        Layer first deeper ->
            Layer item (push ( first, first ) deeper)


{-| The same in two functions that call each other.
-}
pushOdd : a -> Nested a -> Nested a
pushOdd item nested =
    case nested of
        Empty ->
            Layer item Empty

        Layer first deeper ->
            Layer item (pushEven ( first, first ) deeper)


pushEven : a -> Nested a -> Nested a
pushEven item nested =
    case nested of
        Empty ->
            Layer item Empty

        Layer first deeper ->
            Layer item (pushOdd ( item, first ) deeper)


depth : Nested a -> Int
depth nested =
    case nested of
        Empty ->
            0

        Layer _ deeper ->
            1 + depth deeper


work : String
work =
    [ push, pushOdd, pushEven ]
        |> List.map (\add -> List.range 1 5 |> List.foldl add Empty |> depth |> String.fromInt)
        |> String.join " "
