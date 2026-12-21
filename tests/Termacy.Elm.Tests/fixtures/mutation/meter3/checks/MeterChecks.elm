module MeterChecks exposing (readingNeverLowersLitres)

import Meter


{-| A reading never makes the meter show fewer litres.
-}
readingNeverLowersLitres : Meter.Settings -> Int -> Bool
readingNeverLowersLitres settings count =
    case Meter.new settings of
        Nothing ->
            True

        Just meter ->
            case Meter.add count meter of
                Ok after ->
                    Meter.litres after >= Meter.litres meter

                Err _ ->
                    True
