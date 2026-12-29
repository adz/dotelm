module Meter exposing (Alarm(..), Meter, Problem(..), Settings, add, fromJson, litres, new, settingsDecoder)

import Json.Decode as Decode exposing (Decoder)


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


type Problem
    = Unreadable String
    | Invalid Settings


settingsDecoder : Decoder Settings
settingsDecoder =
    Decode.map3 Settings
        (Decode.field "kFactor" Decode.int)
        (Decode.field "maxPerReading" Decode.int)
        (Decode.field "capacity" Decode.int)


{-| Settings from anywhere: a file, a web request, a database.
-}
fromJson : String -> Result Problem Meter
fromJson text =
    case Decode.decodeString settingsDecoder text of
        Err error ->
            Err (Unreadable (Decode.errorToString error))

        Ok settings ->
            new settings |> Result.fromMaybe (Invalid settings)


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


add : Int -> Meter -> Result Alarm Meter
add count meter =
    ensures
        case result of
            Ok after ->
                pulses after >= pulses meter

            Err _ ->
                True
    ensures
        case result of
            Ok after ->
                inWholeLitres after >= inWholeLitres meter

            Err _ ->
                True
    case meter of
        Meter m ->
            if count < 0 || count > m.settings.maxPerReading then
                Err OutOfRange

            else if count > m.settings.capacity - m.pulses then
                Err Full

            else
                Ok (Meter { m | pulses = m.pulses + count })


litres : Meter -> Int
litres (Meter m) =
    wholeLitres m.settings.kFactor m.pulses


{-| The pulses without those of a litre that is not full yet.
-}
inWholeLitres : Meter -> Int
inWholeLitres (Meter m) =
    m.pulses - modBy m.settings.kFactor m.pulses


wholeLitres : Int -> Int -> Int
wholeLitres kFactor count =
    requires kFactor > 0
    count // kFactor


pulses : Meter -> Int
pulses (Meter m) =
    m.pulses
