module Meter exposing (Alarm(..), Meter, Settings, add, litres, new)


type alias Settings =
    { kFactor : Int, maxPerReading : Int, capacity : Int }


type Meter =
    invariant (Meter m) ->
        validSettings m.settings
            && (m.pulses >= 0)
            && (m.pulses <= m.settings.capacity)
    | Meter { settings : Settings, pulses : Int }


type Alarm
    = OutOfRange
    | Full


{-| The largest count the pulse counter can hold.
-}
counterLimit : Int
counterLimit =
    1000000000000000


new : Settings -> Maybe Meter
new settings =
    if validSettings settings then
        Just (Meter { settings = settings, pulses = 0 })

    else
        Nothing


validSettings : Settings -> Bool
validSettings settings =
    (settings.kFactor > 0)
        && (settings.maxPerReading > 0)
        && (settings.maxPerReading <= settings.capacity)
        && (settings.capacity <= counterLimit)


add : Int -> Meter -> Result Alarm Meter
add count meter =
    ensures
        case result of
            Ok after ->
                pulses after >= pulses meter

            Err _ ->
                True
    case meter of
        Meter m ->
            if count < 0 || count > m.settings.maxPerReading then
                Err OutOfRange

            else if m.pulses + count > m.settings.capacity then
                Err Full

            else
                Ok (Meter { m | pulses = m.pulses + count })


litres : Meter -> Int
litres (Meter m) =
    m.pulses // m.settings.kFactor


pulses : Meter -> Int
pulses (Meter m) =
    m.pulses
