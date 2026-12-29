# Control.Logic

In the package dotelm/control. To use it: `dotelm install dotelm/control`

The building blocks that a PLC has for its logic, as ordinary functions. What a block remembers is a part of the
state of your logic: it takes the old value last, and gives the new one first.

`dotelm check` has proved the `ensures` of each block, and uses them to prove the rules of your own logic. It also
refuses settings that make no sense, such as a delay below 0. Times and measurements may be anything.

## Delay

```elm
type alias Delay =
    invariant delay -> delay >= 0 && delay <= 86400000
    Int
```

How long something takes, in milliseconds: up to a day.

## Timer

```elm
type alias Timer =
    Maybe Int
```

When a timer is done, or `Nothing` while it does not run. A state begins with `Nothing`.

`Control.now` begins anew when the computer does, so do not keep a timer for longer than the program runs.

## onDelay

```elm
onDelay : Delay -> Int -> Bool -> Timer -> ( Timer, Bool )
```

On once the input has been on for so long, and off as soon as the input is off (TON).

    ( timer, isReady ) =
        Logic.onDelay 3000 inputs.now inputs.pressure state.pressureTimer

## offDelay

```elm
offDelay : Delay -> Int -> Bool -> Timer -> ( Timer, Bool )
```

On while the input is on, and for so long after it went off (TOF).

## Pulse

```elm
type alias Pulse =
    { wasOn : Bool, ends : Timer }
```

What `pulse` remembers.

## noPulse

```elm
noPulse : Pulse
```

No pulse yet, for the start of a state.

## pulse

```elm
pulse : Delay -> Int -> Bool -> Pulse -> ( Pulse, Bool )
```

On for so long each time the input comes on (TP). It does not matter how long the input stays on, and a pulse is not
made longer when the input comes on again.

## rising

```elm
rising : Bool -> Bool -> ( Bool, Bool )
```

On in the one scan in which the input came on (R_TRIG). It remembers what the input was.

    ( wasPressed, isPressed ) =
        Logic.rising inputs.button state.wasPressed

## falling

```elm
falling : Bool -> Bool -> ( Bool, Bool )
```

On in the one scan in which the input went off (F_TRIG).

## latch

```elm
latch : { set : Bool, reset : Bool } -> Bool -> Bool
```

Stays on from `set` until `reset`. When both are on, `reset` counts (RS).

    running =
        Logic.latch { set = inputs.start, reset = inputs.stop } state.running

## scaled

```elm
scaled : { low : Int, high : Int, from : Int, to : Int } -> Int -> Int
```

A raw measurement as a value: `scaled { low = 4000, high = 20000, from = 0, to = 100 }` makes a percentage of
microamperes. What is measured outside of `low` and `high` counts as the nearest of them.

## unlessBroken

```elm
unlessBroken : Int -> Int -> Maybe Int
```

`Nothing` when a raw measurement is lower than a working sensor can give, as with a broken wire:
`unlessBroken 3600` for 4 to 20 mA. The logic then has to say what it does without a value.

## ramp

```elm
ramp : Int -> Int -> Int -> Int
```

Goes to a wanted value in steps, at most so much in each scan, as for a soft start.

    speed =
        Logic.ramp 5 inputs.wantedSpeed state.speed

## smooth

```elm
smooth : Int -> Int -> Int -> Int
```

Follows a noisy measurement slowly: with weight 8 each scan goes an eighth of the way, and at least by 1.
