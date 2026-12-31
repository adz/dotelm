module Pigeonhole exposing
    ( allIn
    , holes
    , holesHave
    , holesHaveAll
    , isLonger
    , moreThanHoles
    , principle
    , without
    , withoutIsShorter
    , withoutKeeps
    , withoutKeepsAll
    )

{-| With more pigeons than holes, two pigeons share a hole. All of this is lemmas, as those in `Table`.

The proof takes one pigeon after the other. Either a later one has the same hole, or its hole can go: then there is one
hole less for one pigeon less.

-}

import Duplicates exposing (repeats)
import Positions exposing (isLongerThan)
import Table exposing (isWithin)


{-| A pigeon is the number of its hole, and there are `count` holes. The promise says nothing of where the two are:
`Positions.firstTwo` finds them.
-}
principle : Int -> List Int -> Bool
principle count pigeons =
    requires count >= 0 && isLongerThan count pigeons && List.all (isWithin count) pigeons
    ensures result && repeats pigeons
    holesHaveAll count pigeons pigeons && moreThanHoles (holes count pigeons) pigeons


{-| The same with the holes in a list.
-}
moreThanHoles : List Int -> List Int -> Bool
moreThanHoles some pigeons =
    requires isLonger some pigeons && allIn some pigeons
    ensures result && repeats pigeons
    case pigeons of
        [] ->
            False

        pigeon :: later ->
            List.member pigeon later
                || (withoutKeepsAll pigeon some later
                        && withoutIsShorter pigeon some pigeon later
                        && moreThanHoles (without pigeon some) later
                   )


isLonger : List Int -> List Int -> Bool
isLonger short long =
    case long of
        [] ->
            False

        _ :: later ->
            case short of
                [] ->
                    True

                _ :: others ->
                    isLonger others later


allIn : List Int -> List Int -> Bool
allIn some pigeons =
    case pigeons of
        [] ->
            True

        pigeon :: later ->
            List.member pigeon some && allIn some later



-- ONE HOLE LESS


without : Int -> List Int -> List Int
without hole some =
    case some of
        [] ->
            []

        first :: others ->
            if first == hole then
                others

            else
                first :: without hole others


withoutKeeps : Int -> Int -> List Int -> Bool
withoutKeeps hole other some =
    requires other /= hole
    ensures result && List.member other (without hole some) == List.member other some
    case some of
        [] ->
            True

        _ :: others ->
            withoutKeeps hole other others


withoutKeepsAll : Int -> List Int -> List Int -> Bool
withoutKeepsAll hole some pigeons =
    requires not (List.member hole pigeons) && allIn some pigeons
    ensures result && allIn (without hole some) pigeons
    case pigeons of
        [] ->
            True

        pigeon :: later ->
            withoutKeeps hole pigeon some && withoutKeepsAll hole some later


withoutIsShorter : Int -> List Int -> Int -> List Int -> Bool
withoutIsShorter hole some pigeon later =
    requires List.member hole some && isLonger some (pigeon :: later)
    ensures result && isLonger (without hole some) later
    case some of
        [] ->
            False

        first :: others ->
            first
                == hole
                || (case later of
                        [] ->
                            False

                        next :: rest ->
                            withoutIsShorter hole others next rest
                   )



-- HOLES WITH NUMBERS


{-| The numbers below `count`, the largest first. It goes through the pigeons, because a proof can follow a list to its
end, and there are enough of them.
-}
holes : Int -> List Int -> List Int
holes count pigeons =
    requires count >= 0
    ensures isLonger result pigeons || not (isLongerThan count pigeons)
    case pigeons of
        [] ->
            []

        _ :: later ->
            if count == 0 then
                []

            else
                (count - 1) :: holes (count - 1) later


holesHave : Int -> Int -> List Int -> Bool
holesHave number count pigeons =
    requires isWithin count number && isLongerThan count pigeons
    ensures result && List.member number (holes count pigeons)
    case pigeons of
        [] ->
            False

        _ :: later ->
            number == count - 1 || holesHave number (count - 1) later


holesHaveAll : Int -> List Int -> List Int -> Bool
holesHaveAll count pigeons numbers =
    requires count >= 0 && isLongerThan count pigeons && List.all (isWithin count) numbers
    ensures result && allIn (holes count pigeons) numbers
    case numbers of
        [] ->
            True

        number :: later ->
            holesHave number count pigeons && holesHaveAll count pigeons later
