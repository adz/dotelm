module DuplicatesChecks exposing (equalPositionsAreFound, foundMeansEqualPositions, pigeonsShareAHole)

{-| `hasDuplicate` is true exactly when two positions hold the same value. Elm has no "there is", so this takes two
rules: whichever two positions there are, it is true, and when it is true, `Positions.firstTwo` has two.
-}

import Duplicates exposing (hasDuplicate)
import Pigeonhole
import Positions
import Table


equalPositionsAreFound : Int -> Int -> List Int -> Bool
equalPositionsAreFound first second values =
    if Positions.areEqual first second values then
        Positions.equalMeansRepeats first second values && hasDuplicate values

    else
        True


foundMeansEqualPositions : Int -> List Int -> Bool
foundMeansEqualPositions room values =
    if hasDuplicate values && not (Positions.isLongerThan room values) then
        hasEqualPositions room values

    else
        True


pigeonsShareAHole : Int -> Int -> List Int -> Bool
pigeonsShareAHole room count pigeons =
    if
        (count >= 0)
            && Positions.isLongerThan count pigeons
            && List.all (Table.isWithin count) pigeons
            && not (Positions.isLongerThan room pigeons)
    then
        Pigeonhole.principle count pigeons && hasEqualPositions room pigeons

    else
        True


hasEqualPositions : Int -> List Int -> Bool
hasEqualPositions room values =
    requires not (Positions.isLongerThan room values)
    case Positions.firstTwo room values of
        Just ( first, second ) ->
            Positions.areEqual first second values

        Nothing ->
            False
