module Positions exposing (areEqual, equalMeansRepeats, firstTwo, isLongerThan, positionOf, valueAt)

{-| The positions of a list, from 0, and two of them that hold the same value.
-}

import Duplicates exposing (repeats)


valueAt : Int -> List Int -> Maybe Int
valueAt position values =
    requires position >= 0
    ensures
        case result of
            Just value ->
                List.member value values

            Nothing ->
                True
    case values of
        [] ->
            Nothing

        value :: later ->
            if position == 0 then
                Just value

            else
                valueAt (position - 1) later


{-| Whether these are two positions of the list, in this order, that hold the same value.
-}
areEqual : Int -> Int -> List Int -> Bool
areEqual first second values =
    0 <= first && first < second && valueAt first values /= Nothing && valueAt first values == valueAt second values


isLongerThan : Int -> List Int -> Bool
isLongerThan count values =
    ensures result || count >= 0
    case values of
        [] ->
            count < 0

        _ :: later ->
            count <= 0 || isLongerThan (count - 1) later


{-| Two positions with the same value, if there are any. A position is an `Int`, which has a largest number, so the list
may be no longer than one: `room`.
-}
firstTwo : Int -> List Int -> Maybe ( Int, Int )
firstTwo room values =
    requires not (isLongerThan room values)
    ensures
        case result of
            Just ( first, second ) ->
                areEqual first second values && second < room

            Nothing ->
                not (repeats values)
    case values of
        [] ->
            Nothing

        value :: later ->
            if List.member value later then
                Just ( 0, 1 + positionOf (room - 1) value later )

            else
                case firstTwo (room - 1) later of
                    Just ( first, second ) ->
                        Just ( first + 1, second + 1 )

                    Nothing ->
                        Nothing


positionOf : Int -> Int -> List Int -> Int
positionOf room value values =
    requires not (isLongerThan room values) && List.member value values
    ensures 0 <= result && result < room && valueAt result values == Just value
    case values of
        [] ->
            0

        first :: later ->
            if first == value then
                0

            else
                1 + positionOf (room - 1) value later


{-| A lemma, as those in `Table`.
-}
equalMeansRepeats : Int -> Int -> List Int -> Bool
equalMeansRepeats first second values =
    requires areEqual first second values
    ensures result && repeats values
    case values of
        [] ->
            False

        _ :: later ->
            first == 0 || equalMeansRepeats (first - 1) (second - 1) later
