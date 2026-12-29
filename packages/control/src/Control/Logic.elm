module Control.Logic exposing
    ( Delay, Timer, onDelay, offDelay
    , Pulse, noPulse, pulse
    , rising, falling, latch
    , scaled, unlessBroken, ramp, smooth
    )

{-| The building blocks that a PLC has for its logic, as ordinary functions. What a block remembers is a part of the
state of your logic: it takes the old value last, and gives the new one first.

`dotelm check` has proved the `ensures` of each block, and uses them to prove the rules of your own logic. It also
refuses settings that make no sense, such as a delay below 0. Times and measurements may be anything.


# Timers

@docs Delay, Timer, onDelay, offDelay

@docs Pulse, noPulse, pulse


# Buttons and switches

@docs rising, falling, latch


# Measurements

@docs scaled, unlessBroken, ramp, smooth

-}


{-| How long something takes, in milliseconds: up to a day.
-}
type alias Delay =
    Int
invariant delay -> delay >= 0 && delay <= 86400000


{-| When a timer is done, or `Nothing` while it does not run. A state begins with `Nothing`.

`Control.now` begins anew when the computer does, so do not keep a timer for longer than the program runs.

-}
type alias Timer =
    Maybe Int


{-| No clock gets as far as this, and no measurement. Below it nothing here can become too large for an `Int`.
-}
most : Int
most =
    1000000000000000


later : Int -> Delay -> Int
later now delay =
    ensures now < 0 || now > most || result == now + delay
    clamp 0 most now + delay


near : Int -> Int
near value =
    ensures value < -most || value > most || result == value
    ensures result >= -most && result <= most
    clamp -most most value


{-| On once the input has been on for so long, and off as soon as the input is off (TON).

    ( timer, isReady ) =
        Logic.onDelay 3000 inputs.now inputs.pressure state.pressureTimer

-}
onDelay : Delay -> Int -> Bool -> Timer -> ( Timer, Bool )
onDelay delay now isOn timer =
    ensures not (Tuple.second result) || isOn
    ensures not isOn || Tuple.second result == (now >= Maybe.withDefault (later now delay) timer)
    ensures isOn || Tuple.first result == Nothing
    if isOn then
        let
            readyAt =
                Maybe.withDefault (later now delay) timer
        in
        ( Just readyAt, now >= readyAt )

    else
        ( Nothing, False )


{-| On while the input is on, and for so long after it went off (TOF).
-}
offDelay : Delay -> Int -> Bool -> Timer -> ( Timer, Bool )
offDelay delay now isOn timer =
    ensures not isOn || result == ( Just (later now delay), True )
    ensures isOn || Tuple.second result == (now < Maybe.withDefault now timer)
    if isOn then
        ( Just (later now delay), True )

    else if now < Maybe.withDefault now timer then
        ( timer, True )

    else
        ( Nothing, False )


{-| What `pulse` remembers.
-}
type alias Pulse =
    { wasOn : Bool, ends : Timer }


{-| No pulse yet, for the start of a state.
-}
noPulse : Pulse
noPulse =
    { wasOn = False, ends = Nothing }


{-| On for so long each time the input comes on (TP). It does not matter how long the input stays on, and a pulse is not
made longer when the input comes on again.
-}
pulse : Delay -> Int -> Bool -> Pulse -> ( Pulse, Bool )
pulse length now isOn old =
    ensures Tuple.second result == (now < Maybe.withDefault now (Tuple.first result).ends)
    ensures (Tuple.first result).ends == old.ends || Maybe.withDefault 0 (Tuple.first result).ends <= later now length
    ensures not (Tuple.second result) || now < Maybe.withDefault now old.ends || (isOn && not old.wasOn)
    if now < Maybe.withDefault now old.ends then
        ( { wasOn = isOn, ends = old.ends }, True )

    else if isOn && not old.wasOn && now < later now length then
        ( { wasOn = isOn, ends = Just (later now length) }, True )

    else
        ( { wasOn = isOn, ends = Nothing }, False )


{-| On in the one scan in which the input came on (R_TRIG). It remembers what the input was.

    ( wasPressed, isPressed ) =
        Logic.rising inputs.button state.wasPressed

-}
rising : Bool -> Bool -> ( Bool, Bool )
rising isOn wasOn =
    ensures result == ( isOn, isOn && not wasOn )
    ( isOn, isOn && not wasOn )


{-| On in the one scan in which the input went off (F_TRIG).
-}
falling : Bool -> Bool -> ( Bool, Bool )
falling isOn wasOn =
    ensures result == ( isOn, wasOn && not isOn )
    ( isOn, wasOn && not isOn )


{-| Stays on from `set` until `reset`. When both are on, `reset` counts (RS).

    running =
        Logic.latch { set = inputs.start, reset = inputs.stop } state.running

-}
latch : { set : Bool, reset : Bool } -> Bool -> Bool
latch { set, reset } wasOn =
    ensures not (reset && result)
    ensures reset || result == (set || wasOn)
    not reset && (set || wasOn)


{-| A raw measurement as a value: `scaled { low = 4000, high = 20000, from = 0, to = 100 }` makes a percentage of
microamperes. What is measured outside of `low` and `high` counts as the nearest of them.
-}
scaled : { low : Int, high : Int, from : Int, to : Int } -> Int -> Int
scaled range raw =
    requires range.low < range.high && range.from <= range.to
    requires range.low >= -65535 && range.high <= 65535 && range.from >= -1000000 && range.to <= 1000000
    ensures result >= range.from && result <= range.to
    ensures raw > range.low || result == range.from
    ensures raw < range.high || result == range.to
    range.from + (clamp range.low range.high raw - range.low) * (range.to - range.from) // (range.high - range.low)


{-| `Nothing` when a raw measurement is lower than a working sensor can give, as with a broken wire:
`unlessBroken 3600` for 4 to 20 mA. The logic then has to say what it does without a value.
-}
unlessBroken : Int -> Int -> Maybe Int
unlessBroken least raw =
    ensures
        result
            == (if raw < least then
                    Nothing

                else
                    Just raw
               )
    if raw < least then
        Nothing

    else
        Just raw


{-| Goes to a wanted value in steps, at most so much in each scan, as for a soft start.

    speed =
        Logic.ramp 5 inputs.wantedSpeed state.speed

-}
ramp : Int -> Int -> Int -> Int
ramp step wanted before =
    requires step >= 0 && step <= 1000000000
    ensures near before /= before || abs (result - before) <= step
    ensures near before /= before || near wanted /= wanted || abs (wanted - before) > step || result == wanted
    near before + clamp -step step (near wanted - near before)


{-| Follows a noisy measurement slowly: with weight 8 each scan goes an eighth of the way, and at least by 1.
-}
smooth : Int -> Int -> Int -> Int
smooth weight raw before =
    requires weight >= 1 && weight <= 1000
    ensures near raw /= raw || near before /= before || (result >= min raw before && result <= max raw before)
    ensures near raw /= raw || near before /= before || result /= before || raw == before
    let
        way =
            near raw - near before

        step =
            way // weight
    in
    if step /= 0 then
        near before + step

    else
        near before + clamp -1 1 way
