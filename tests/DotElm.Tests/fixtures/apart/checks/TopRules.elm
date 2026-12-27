module TopRules exposing (levelIsKnown, percentIsNotNegative, spareIsPositive, totalCounts)

import Low
import Middle
import Top


levelIsKnown : Int -> Bool
levelIsKnown given =
    Top.level given == 1 || Top.level given == 2


percentIsNotNegative : Int -> Bool
percentIsNotNegative given =
    Top.percent given >= 0


spareIsPositive : Int -> Bool
spareIsPositive given =
    Middle.spare given > 0


totalCounts : List Int -> List Int -> Bool
totalCounts first second =
    Top.total first second == Low.count first + Low.count second
