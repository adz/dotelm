module Tank exposing (Inputs, Outputs, State, safe, scan, start)

{-| The logic of a heated tank. It only calculates, so its rules can be proved.
-}


type alias Inputs =
    { level : Int
    , temperature : Int
    , stopPressed : Bool
    }


type alias Outputs =
    { heater : Bool
    , inlet : Bool
    }


type alias State =
    { filling : Bool
    , heating : Bool
    }


start : State
start =
    { filling = False, heating = False }


{-| What can do no harm.
-}
safe : Outputs
safe =
    { heater = False, inlet = False }


{-| Fills up to 80 and again below 60, and heats up to 60 degrees and again below 55.
-}
scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ensures not (Tuple.second result).heater || inputs.level >= 30
    ensures not (Tuple.second result).heater || inputs.temperature < 60
    ensures not (Tuple.second result).inlet || inputs.level < 80
    ensures not inputs.stopPressed || Tuple.second result == safe
    if inputs.stopPressed then
        ( start, safe )

    else
        let
            filling =
                inputs.level < 60 || (state.filling && inputs.level < 80)

            heating =
                inputs.level >= 30 && (inputs.temperature < 55 || (state.heating && inputs.temperature < 60))
        in
        ( { filling = filling, heating = heating }, { heater = heating, inlet = filling } )
