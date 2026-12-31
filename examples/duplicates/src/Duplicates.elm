module Duplicates exposing (hasDuplicate, repeats, searchList, searchSmall, searchTable)

{-| Whether a list holds the same number twice, in two ways: one for any numbers, and a faster one for small numbers.
-}

import Table exposing (Table)


{-| What the answer has to be. `checks/DuplicatesChecks.elm` says the same with two positions.
-}
repeats : List Int -> Bool
repeats values =
    case values of
        [] ->
            False

        value :: later ->
            List.member value later || repeats later


hasDuplicate : List Int -> Bool
hasDuplicate values =
    ensures result == repeats values
    if List.all (Table.isWithin 65536) values then
        searchSmall values

    else
        searchList [] values



-- ANY NUMBERS


{-| Looks for each value among those `before` it. The promise is what Dafny calls the invariant of the loop.
-}
searchList : List Int -> List Int -> Bool
searchList before values =
    ensures result == (repeats values || shareValue before values)
    case values of
        [] ->
            False

        value :: later ->
            List.member value before || searchList (value :: before) later


{-| Only conditions use it. It goes through `values`, and promises what going through `before` would give: that is the
step that `searchList` takes.
-}
shareValue : List Int -> List Int -> Bool
shareValue before values =
    ensures
        case before of
            [] ->
                not result

            first :: others ->
                result == (List.member first values || shareValue others values)
    case values of
        [] ->
            False

        value :: later ->
            List.member value before || shareValue before later



-- SMALL NUMBERS


{-| The sizes of a table for the numbers below 65536, and of its halves.
-}
sizes : List Int
sizes =
    [ 65536, 32768, 16384, 8192, 4096, 2048, 1024, 512, 256, 128, 64, 32, 16, 8, 4, 2 ]


searchSmall : List Int -> Bool
searchSmall values =
    requires List.all (Table.isWithin 65536) values
    ensures result == repeats values
    searchTable sizes Table.blank values


{-| The table has a mark for each value so far, so that finding one takes 16 steps however many there are.
-}
searchTable : List Int -> Table -> List Int -> Bool
searchTable halves table values =
    requires Table.areHalves halves && List.all (Table.isWithin (Table.sizeOf halves)) values
    ensures
        (case values of
            [] ->
                True

            value :: later ->
                Table.markAddsToAll halves value table later
        )
            && result
            == (repeats values || Table.anyMarked halves table values)
    case values of
        [] ->
            False

        value :: later ->
            Table.isMarked halves value table || searchTable halves (Table.mark halves value table) later
