module Attacks exposing (..)

import Score exposing (Colour(..), limit, ping, score)


{-| False when f gives Red and Green different numbers, b is False and x is the rare number. -}
sameResultOnlyOnOnePath : (Colour -> Int) -> Bool -> Int -> Bool
sameResultOnlyOnOnePath f b x =
    let
        colour =
            if b then
                Red

            else
                Green

        first =
            f Red

        inner =
            if b then
                f colour

            else
                0
    in
    inner == inner && (f colour == first || x /= rare)


{-| The same with a function that has a contract: score Green is 4, score Red is 3. -}
sameScoreOnlyOnOnePath : Bool -> Int -> Bool
sameScoreOnlyOnOnePath b x =
    let
        colour =
            if b then
                Red

            else
                Green

        first =
            score Red

        inner =
            if b then
                score colour

            else
                0
    in
    inner == inner && (score colour == first || x /= rare)


{-| limit is 2, so this is false for the rare number. -}
constantSeenOnOnePath : Int -> Bool
constantSeenOnOnePath x =
    if score Red > 5 then
        limit == 1

    else
        limit == 1 || x /= rare


{-| False at rare - 1: the recursive call goes up, not down. -}
risingCallUnderNot : Int -> Bool
risingCallUnderNot n =
    n >= rare || n < rare - 1 || not (risingCallUnderNot (n + 1))


{-| Never ends for 5 and 6. -}
roundTrip : Int -> Bool
roundTrip n =
    n <= 0 || (roundTrip (n - 1) && back n)


back : Int -> Bool
back n =
    n /= 5 || roundTrip 6


usesPing : Int -> Bool
usesPing n =
    ping n == 7


{-| Not written out, so that samples taken from the source do not find it. -}
rare : Int
rare =
    31607 * 31248 + 77
