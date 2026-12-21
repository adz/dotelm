module Attacks exposing (..)

import Score exposing (Colour(..))


type Tree
    = Leaf
    | Node Tree Int Tree


{-| False when f swaps Red and Green.
-}
twiceIsOnce : (Colour -> Colour) -> Colour -> Int -> Bool
twiceIsOnce f c x =
    f (f c) == f c || x /= rare


{-| False: g may tell the two orders apart.
-}
orderForgotten : (Colour -> Colour -> Int) -> Bool -> Int -> Bool
orderForgotten g b x =
    let
        left =
            if b then
                Red

            else
                Green

        right =
            if b then
                Green

            else
                Red

        seen =
            if b then
                g left right

            else
                g right left
    in
    seen == g Red Green && (g left right == g Red Green || x /= rare)


{-| False: p decides the path on which p was called.
-}
guardedByItself : (Colour -> Bool) -> Colour -> Int -> Bool
guardedByItself p c x =
    if p c then
        p Red || x /= rare

    else
        not (p c)


{-| True: equal arguments give equal results on the path where they are equal.
-}
trueOnPath : (Colour -> Int) -> Colour -> Bool
trueOnPath f c =
    c /= Red || f c == f Red


{-| False below zero or at the rare number; the step is a negative literal.
-}
negativeStep : Int -> Bool
negativeStep n =
    n /= rare && (n <= 0 || n > rare + 3 || not (negativeStep (n - -1)) || negativeStep (n - 1))


{-| False for a rare number anywhere; the recursive call is on the whole tree again.
-}
sameTree : Tree -> Bool
sameTree tree =
    case tree of
        Leaf ->
            True

        Node left n right ->
            n /= rare || not (sameTree left) || sameTree (Node left (n - 1) right) && n == 0


{-| True: plain tree induction.
-}
treeTrue : Tree -> Bool
treeTrue tree =
    case tree of
        Leaf ->
            True

        Node left _ right ->
            treeTrue left && treeTrue right


positive : Int -> Int
positive number =
    requires number > 0
    ensures result > 0
    if number > 0 then
        number

    else
        0 - 1


{-| The promise holds only where requires holds: false for b = False.
-}
promiseLeaks : Bool -> Int -> Bool
promiseLeaks b n =
    let
        used =
            if b && n > 0 then
                positive n

            else
                1
    in
    used > 0 && (n > 0 || n /= 0 - rare)


rare : Int
rare =
    31607 * 31248 + 77
