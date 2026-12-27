module LowRules exposing (countIsNotNegative, joinedCounts, joinedIsPositive, smallerIsOne)

import Low


smallerIsOne : Int -> Int -> Bool
smallerIsOne one other =
    Low.smaller one other == one || Low.smaller one other == other


countIsNotNegative : List Int -> Bool
countIsNotNegative items =
    Low.count items >= 0


joinedCounts : List Int -> List Int -> Bool
joinedCounts first second =
    Low.count (Low.joined first second) == Low.count first + Low.count second


joinedIsPositive : List Int -> List Int -> Bool
joinedIsPositive first second =
    not (Low.positive first && Low.positive second) || Low.positive (Low.joined first second)
