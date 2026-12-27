module Middle exposing (backwards, between, bothCounts, spare)

import Low


between : Int -> Int -> Int -> Int
between least most given =
    requires least <= most
    ensures result >= least
    ensures result <= most
    Low.atLeast least (Low.smaller most given)


spare : Int -> Int
spare given =
    ensures result >= 1
    Low.atLeast 1 given


bothCounts : List Int -> List Int -> Int
bothCounts first second =
    Low.count (Low.joined first second)


backwards : List Int -> List Int
backwards given =
    requires Low.positive given
    ensures Low.positive result
    case given of
        [] ->
            []

        item :: rest ->
            Low.joined (backwards rest) [ item ]
