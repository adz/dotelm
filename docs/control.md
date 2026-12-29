# Control programs

A control program reads its inputs, works out its outputs and writes them, at a fixed interval, as a PLC does. You write
the logic. `Control` does the rest and makes the outputs safe when anything goes wrong.

```bash
dotelm new tank --control
cd tank
dotelm run --project .
dotelm check --project . --watch
```

This makes the example of this page and runs it with a pretend tank, which prints what is done to it. Ctrl+C stops it.

For the computer at the equipment, `dotelm build --project . --as exe --out tank` makes one file that needs neither
dotelm nor .NET there. `dotelm build --help` has the other ways.

`dotelm run --project . --watch` starts the program again whenever its code changes. The version before first makes its
outputs safe, closes its connections and ends; only then does the new one start, as if for the first time. A version
with errors is not started, and the one before runs on. A change in a library's .NET code needs a new `dotelm run`.

## The logic

The logic is a function. It gets the inputs and what it remembered, and gives what to remember and the outputs. This is
the tank in the example, which has a heater and an inlet valve:

```elm
scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    returns ( _, outputs )
    ensures not outputs.heater || inputs.level >= 30
    ensures not inputs.stopPressed || outputs == safe
    if inputs.stopPressed then
        ( start, safe )

    else
        ...
```

`returns` gives names to the parts of the result, for the rules below it. The first rule says that the heater is only on when the level is at least 30. `dotelm check` proves it for every input
and every remembered state, or gives values that break it.

### Timers, edges and other blocks

`Control.Logic` has the blocks of a PLC as functions. This pump starts once its pressure has held for 3 seconds:

```elm
scan inputs state =
    returns ( _, isRunning )
    ensures not isRunning || (inputs.pressure && not inputs.stop)
    let
        ( timer, isReady ) =
            Logic.onDelay 3000 inputs.now inputs.pressure state.pressureTimer

        running =
            Logic.latch { set = inputs.start, reset = inputs.stop || not isReady } state.running
    in
    ( { pressureTimer = timer, running = running }, running )
```

| Block | On a PLC | What it does |
| --- | --- | --- |
| `onDelay`, `offDelay`, `pulse` | TON, TOF, TP | on later, off later, on for so long |
| `rising`, `falling` | R_TRIG, F_TRIG | on in the one scan in which the input changed |
| `latch` | RS | on until it is reset. `reset` counts when both are on |
| `scaled` | NORM_X and SCALE_X | 4 to 20 mA as 0 to 100 %, and never outside of that |
| `unlessBroken` | wire break | `Nothing` when a sensor gives less than it can |
| `ramp`, `smooth` | ramp, filter | goes to a value in steps, follows a noisy one slowly |

- **What a block remembers is a field of your state.** It takes the old value last and gives the new one first.
- **`now` comes from `Control.now`,** read with the inputs.
- **What each block promises is proved,** and `dotelm check` uses it for your own rules, as for the one above.
- **A counter needs no block:** `if isPressed then state.count + 1 else state.count`, with a limit.
- `ramp` and `smooth` move once in every scan, so how fast they are depends on `every`.

### If nobody changes the outputs any more

A proved rule holds at the moment of the scan. When the power of the computer fails, or after `kill -9`, the equipment
may keep the last outputs, and the process goes on without the program. So ask of every combination of outputs: **is it
still safe if nobody changes it any more?** If not, add a rule that forbids the combination.

For example, a tank that can also be drained was given this rule, which `dotelm check` proved:

```elm
ensures not outputs.heater || inputs.level >= 25
```

The program drained the tank and heated it at the same time. Every scan kept the rule, because the level was above 25.
Then the power failed, the tank ran on, and the heater was on in a tank that was nearly empty. The missing rule names
the combination:

```elm
ensures not (outputs.heater && outputs.drain)
```

Such a rule does not make every output safe: a pump that stays on fills the tank until something else stops it. For that
the equipment needs a watchdog ([What it cannot do](#what-it-cannot-do)).

### It is Elm's `update`

If you know Elm, you know this already:

| Elm | Here |
| --- | --- |
| A message | The inputs of this scan |
| `update` | `scan` |
| A command | The outputs |
| A command that brings a message back | `Control.ask`, and `Control.answer` in a later scan |
| A subscription | `read`, in every scan |

The outputs are plain data instead of a `Cmd`, so a rule can say what they may be. `Control.run` adds what equipment
needs and Elm's runtime does not have: a time limit for every scan, and safe outputs however it ends.

### Several state machines

Keep each machine in a module of its own, which knows nothing of the others. A root gives them commands and reads how
they are:

```elm
scan inputs state =
    returns ( _, outputs )
    ensures not outputs.runPump || inputs.valve.isOpen
    let
        ( valve, openValve ) =
            state.valve |> Valve.scan (valveCommand inputs state) inputs.valve

        ( pump, runPump ) =
            state.pump |> Pump.scan (pumpCommand inputs valve)
    in
    ( { valve = valve, pump = pump }, { openValve = openValve, runPump = runPump } )

pumpCommand inputs valve =
    if inputs.fillWanted && Valve.status valve == Valve.Opened then Pump.Run else Pump.Stop
```

- **The values give the order.** The pump's command uses `valve`, which is what the valve decided in this scan. With
  `state.valve` it would be the scan before. Two machines that each need the other's new value are an error (G002).
- **A rule about one machine belongs in its module,** and a rule about several in the root.
- **Each machine keeps its own times.** One scan runs them all, and each compares `now` with the time it waits for.

Machines whose order matters belong in one scan. Those that are independent can have
[a loop each](#several-loops-and-jobs).

## Running it

```elm
main : Task String ()
main =
    Control.run
        { every = 100
        , limit = 50
        , keep = 10 * 60 * 1000
        , read = Task.map2 inputs Plant.level Plant.temperature
        , scan = Tank.scan
        , write = write
        , safe = Tank.safe
        , down = \_ -> []
        , retry = 1000
        , start = Tank.start
        }
```

- `every` is the time from one scan to the next, in milliseconds. `limit` is the longest that one scan may take.
  Choose it from the equipment: longer than its slowest normal answer, and no longer than the outputs may safely stay as
  they are.
- `keep` is for how many milliseconds the last scans are remembered, here ten minutes. See
  [What happened before a fault](#what-happened-before-a-fault).
- `read` and `write` talk to the equipment. Nothing else does: the logic only calculates.
- `safe` are the outputs that can do no harm. Add a check that they are what you mean by that.
- `down` gives the steps before the safe outputs, when their order matters.
- `retry` is how many milliseconds to wait before it tries again after a fault of the equipment.

`Control.run` writes the safe outputs first. Then it reads and calculates once without writing the result, and does not
count the time of the first write, so that everything is ready before `limit` applies. After that it scans:

| What happens | What it does |
| --- | --- |
| Reading or writing fails, or a scan takes longer than `limit` | Makes the outputs safe, and tries again after `retry` |
| The logic has a fault, such as an overflow, or alone takes longer than `limit` | Makes the outputs safe, then fails with the reason |
| The program is stopped: Ctrl+C, `kill`, a service manager, a closed terminal | Makes the outputs safe, then ends |

The message says whether the safe outputs were written. A write that has begun is waited for first, so that it cannot
arrive after them.

### Trying again

After a fault of the equipment the logic goes on from the state it had, so a batch is not begun anew because a cable was
loose. Every try writes the safe outputs first. The program says once that something is wrong and once that it works
again, however many tries that takes.

If the logic must not simply go on after a long gap, let it compare the time: with `Control.now` in its inputs and the
time of the last scan in its state it can see the gap.

With `retry = 0` the loop fails instead, and whatever started the program decides what comes next.

### The order of switching off

`safe` is written in one go. When the pump must stop before the valve closes, `down` gives the steps in between. It gets
the outputs that were written last:

```elm
down = \last -> [ { last | pump = False } ]
```

The steps are written in order, and `safe` always after them. All steps together get `limit`, or a second when `limit`
is shorter. One that fails or takes too long ends the steps, and `safe` is written at once.

Setting the computer's clock changes nothing: scans and limits go by the time that has passed.

## Changing a setpoint while it runs

When the logic uses a setpoint, it is an input like a measured value, here `inputs.recipe`; the state keeps the recipe
of the batch it runs, and safety limits are read from `inputs.settings` directly:

```elm
type State
    = Idle
    | Filling Recipe
    | Heating Recipe

scan inputs state =
    returns ( next, _ )
    ensures recipeStays state next
    case state of
        Idle ->
            ( Filling inputs.recipe, safe )
        Heating recipe ->
            ( Heating recipe, { heater = canHeat recipe } )
```

Only `Idle` with start pressed takes a new `inputs.recipe`; a change during a batch waits for the next batch. A lowered
safety limit applies in the next scan. `dotelm check` proves that a running batch keeps its recipe. A value the logic
does not use, such as an address, does not belong in its inputs. The library that reads setpoints must refuse bad ones;
nothing checks a .NET value against an `invariant`.

## Slow devices

Start with one loop that reads everything in `read`. That is right when every device answers well within a scan. When
one does not, let the logic ask it.

`Control.now` gives the time as an input, in milliseconds. A state says when to ask next, or when to give up:

```elm
type Poll
    = Waiting Int
    | Asked Int

pollNext now answer poll =
    case ( answer, poll ) of
        ( Just _, _ ) ->
            ( Waiting (now + 2000), False )

        ( Nothing, Waiting next ) ->
            if now >= next then ( Asked (now + 1000), True ) else ( poll, False )

        ( Nothing, Asked giveUp ) ->
            if now >= giveUp then ( Asked (now + 1000), True ) else ( poll, False )
```

The `Bool` goes to the outputs, and `write` starts the question. The scan does not wait for the answer, which `read`
gives once, in the first scan after it came:

```elm
main =
    Control.question |> Task.andThen control

control meter =
    Control.run
        { read = Task.map2 inputs Control.now (Control.answer meter)
        , write = \outputs ->
            if outputs.askMeter then Meter.read |> Control.ask meter else Task.succeed ()
        , ...
        }
```

- **The answer is a `Maybe (Result String a)`:** `Nothing` until there is one, and `Err` when the device failed. That
  does not end the program, so the logic must say what it does without a value.
- **Remember when a value came.** Then a rule can say that an old one never heats, and `dotelm check` proves it:
  `ensures not outputs.heater || isFresh inputs.now next.temperature`, with `returns ( next, outputs )` above it.
- **A new question replaces one that is still open,** whose answer never comes.
- **When the loop ends, open questions are stopped before the safe outputs are written.** So read with them, and write
  outputs only in `write`.
- **A question and a write to the same connection take turns.** A device that is slow to answer then holds up the write
  too, and the scan reaches its limit.

A recording has the time and the answers, so replay repeats this as well.

## Several loops and jobs

One loop is enough for most programs. Use more when parts need rates of their own, or when some work is in no hurry:

```elm
main =
    Jobs.shared Nothing
        |> Task.andThen
            (\energy ->
                Jobs.together
                    [ Control.run (fast energy)
                    , Control.run slow
                    , readMeter energy |> Jobs.repeat 60000
                    ]
            )

readMeter energy =
    Meter.read
        |> Jobs.timeout 5000 "the meter does not answer"
        |> Task.andThen (\value -> Jobs.set energy (Just value))
        |> Task.onError (\_ -> Task.succeed ())
```

- **`Jobs.together`** runs loops and jobs at the same time, each loop with its own `every`, `limit` and recording. When
  one ends with a fault the others are stopped, and every loop makes its outputs safe. To let the others go on, handle
  the failure of the one, as `readMeter` does.
- **`Jobs.repeat`** does work again and again, with a wait after each time. It runs on .NET's thread pool.
- **`Jobs.timeout`** fails with your error when work takes too long. The work is told to stop, and has a second to close
  what it has open. What it already did stays done.
- **`Jobs.shared`** is the latest value, which `fast` reads with `Jobs.get energy`. Put the time with it when its age
  matters.

Loops and jobs have no fixed order between them.

**Ask a device from the logic, not with a job and a shared value, when the loop writes to the same connection.** Only an
open `Control.ask` is stopped before the safe outputs are written. A job that still reads can hold them up.

### Sending readings away

A scan must not wait for a message queue or a database either. Put the readings in a `Jobs.Queue`, and let a job send
them:

```elm
write readings outputs =
    Plant.setHeater outputs.heater
        |> Task.andThen (\_ -> Jobs.put readings outputs.report)

send readings =
    Jobs.take readings
        |> Task.andThen (\{ values, lost } -> Broker.publish values lost |> untilItWorks)
        |> Task.andThen (\_ -> send readings)
```

- `Jobs.queue 10000` makes one that holds at most so many. `put` never waits: when it is full the oldest value is lost.
- `take` waits for values and gives all there are, with how many were `lost` since the last time.
- The values are only in memory. What was not sent is gone when the program ends or the power fails.

## What happened before a fault

After a fault the program first makes the outputs safe. Then it saves its last scans and says where. When it tries again
it saves only the first of the faults in a row:

```text
Reading the inputs failed: the level sensor does not answer. The outputs are safe. The last 38 scans are in
/home/me/tank/recordings/2026-12-23T08-40-56-949.recording.jsonl. Trying again every 1000 milliseconds.
```

The file has a line for how it ended and what the logic remembered before the first scan. Then each scan has a line,
with its time in UTC, what it read and what it decided. A scan whose logic failed has no outputs.

- The scans are kept in memory, and older ones are overwritten. Keeping one takes well under a microsecond. Ten minutes
  at ten scans a second, with eight inputs, took about 1 MB. A large state that is new in every scan takes more.
- `keep = 0` remembers and saves nothing.
- The folder `recordings` is made where the program runs. It holds the last ten recordings.
- If saving fails, or takes longer than 10 seconds, the message says so. The outputs are safe by then.
- A program that is stopped saves nothing. After a power failure or `kill -9` the scans are gone.

## Repeating it

Use a saved recording as a check that the logic still decides the same. `dotelm replay` runs the logic over the
recording with the code as it is now, from the remembered state and in the recorded order:

```bash
dotelm replay recordings/2026-12-23T08-40-56-949.recording.jsonl --project . --logic Tank.scan
```

```text
The logic decides the same in all 38 scans.
```

When a scan differs, replay stops at the first one and shows the state before it, its inputs, the recorded decision and
the new one:

```text
Scan 21 at 2026-12-23T08:40:55.1392275Z differs.
State before: { filling = True, heating = False }
Inputs: { level = 20, stopPressed = False, temperature = 20 }
then: { heater = False, inlet = True }
now: { heater = True, inlet = True }
```

It also stops for these, each with the scan, its time, the state before and the inputs:

| What | It shows as well |
| --- | --- |
| A broken `requires`, `ensures` or `invariant`, in the program or a library | the condition and its place, and the result when it is an `ensures` |
| A fault of the logic as it is now | the fault and its place |
| A decision where the recorded program had failed | `the recorded program failed here; now it decides`, with the outputs |

An `invariant` is watched on what functions take and give, also inside records and tuples. It is not watched inside
lists or the cases of a custom type. Of a function that calls itself, only the outermost call is watched.

Keep a recording as a test by copying it to `tests/recordings/Tank.scan/NAME.jsonl`; the folder is the logic.
`dotelm check` repeats it with the tests, and `--watch` repeats it only when the logic or something it calls changed.
When a changed decision is the wanted one, `dotelm approve --project .` writes the new outputs into the recording. It
never accepts a broken rule or a fault.

| Exit | Meaning |
| --- | --- |
| 0 | every scan decides the same and all conditions hold |
| 1 | a differing scan, a broken condition or a fault |
| 2 | the recording or logic cannot be used |

## The equipment

`plant/` is a library of the project: `Plant.elm` declares what can be read and written, and `Plant.fs` does it in .NET.
`IPlant` is what the equipment can do. Replace `PretendPlant` by a class that talks to yours, and give that class in
`Plant.Services`. Keep decisions out of it, because nothing is proved about .NET code.

Equipment that speaks Modbus TCP needs no such library: see [modbus.md](modbus.md).

## Starting again quickly

After a power failure the equipment may keep its last outputs until the program is back, so the time to start counts.
`dotelm run` keeps the program it built in the project's `obj/dotelm` and starts that when nothing has changed: not the
sources, the settings, the libraries, their .NET code or dotelm itself. The control program that `dotelm new --control`
makes then writes its first outputs after 0.2 seconds, where building it again took 0.66 seconds.

The first start after a change builds the program, and the .NET code of a library too. So start a new version once
before you rely on it. A kept program that is damaged, as when the power fails while the disk is writing, is built
again.

## Trying it without equipment

`Control.simulate` runs the same logic against a pretend machine, in an ordinary Elm test. You say what the machine does
with the outputs and what its sensors read. The example's tests, in `tests/Spec.elm`, fill and heat an
empty tank this way.

## What it cannot do

- When the computer or its power fails, or after `kill -9`, nothing here can write outputs. The equipment
  needs a watchdog of its own that makes it safe when no output arrives.
- A write that takes longer than `limit` gets as long once more. Then it is told to stop, gets that time a last time,
  and the safe outputs are written. If it reaches the equipment later still, it can undo them.
- This is not certified for protecting people. Emergency stops belong in hardware made for that.
- .NET gives no hard guarantee about time. Use it for scans of tens of milliseconds or more.
