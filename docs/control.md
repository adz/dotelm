# Control programs

A control program reads its inputs, works out its outputs and writes them, at a fixed interval, as a PLC does. You write
the logic. `Control`, in [builtin/control](../builtin/control), does the rest and makes the outputs safe when anything
goes wrong.

```bash
dotelm new tank --control
cd tank
dotelm run --project .
dotelm check --project . --watch
```

This makes the example of this page and runs it with a pretend tank, which prints what is done to it. Ctrl+C stops it.

`dotelm run --project . --watch` starts the program again whenever its code changes. The version before first makes its
outputs safe, closes its connections and ends; only then does the new one start, as if for the first time. A version with
errors is not started, and the one before runs on. A change in a library's .NET code needs a new `dotelm run`.

## The logic

The logic is a function. It gets the inputs and what it remembered, and gives what to remember and the outputs. This is
the tank in the example, which has a heater and an inlet valve:

```elm
scan : Inputs -> State -> ( State, Outputs )
scan inputs state =
    ensures not (Tuple.second result).heater || inputs.level >= 30
    ensures not inputs.stopPressed || Tuple.second result == safe
    if inputs.stopPressed then
        ( start, safe )

    else
        ...
```

The first rule says that the heater is only on when the level is at least 30. `dotelm check` proves it for every input and
every remembered state, or gives values that break it.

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
        , start = Tank.start
        }
```

- `every` is the time from one scan to the next, in milliseconds. `limit` is the longest that one scan may take.
- `keep` is for how many milliseconds the last scans are remembered, here ten minutes. See
  [What happened before a fault](#what-happened-before-a-fault).
- `read` and `write` talk to the equipment. Nothing else does: the logic only calculates.
- `safe` are the outputs that can do no harm. Add a check that they are what you mean by that.

`Control.run` writes the safe outputs first. Then it reads and calculates once without writing the result, so that
everything is ready before time counts. After that it scans until something ends it:

| What happens | What it does |
| --- | --- |
| Reading or writing fails | Writes the safe outputs, then fails with the reason |
| The logic has a fault, such as an overflow | The same |
| A scan takes longer than `limit`, even if it never ends | The same |
| The program is stopped: Ctrl+C, `kill`, a service manager, a closed terminal | Writes the safe outputs, then ends |

The message says whether the safe outputs were written. A write that has begun is waited for first, so that it cannot
arrive after them.

Setting the computer's clock changes nothing: scans and limits go by the time that has passed.

To start again after a fault, run it again. Wait a moment first, or it tries without pause while a device is away:

```elm
main =
    Control.run loop
        |> Task.onError (\_ -> Process.sleep 1000 |> Task.andThen (\_ -> main))
```

## What happened before a fault

After a fault the program first makes the outputs safe. Then it saves its last scans and says where:

```text
Reading the inputs failed: the level sensor does not answer. The outputs are safe. The last 38 scans are in
/home/me/tank/recordings/2026-12-23T08-40-56-949.recording.jsonl.
```

The file has a line for how it ended and what the logic remembered before the first scan. Then each scan has a line, with
its time in UTC, what it read and what it decided. A scan whose logic failed has no outputs.

- The scans are kept in memory, and older ones are overwritten. Keeping one takes well under a microsecond. Ten minutes
  at ten scans a second, with eight inputs, took about 1 MB. A large state that is new in every scan takes more.
- `keep = 0` remembers and saves nothing.
- The folder `recordings` is made where the program runs. It holds the last ten recordings.
- If saving fails, or takes longer than 10 seconds, the message says so. The outputs are safe by then.
- A program that is stopped saves nothing. After a power failure or `kill -9` the scans are gone.

## Repeating it

`dotelm replay` runs the logic over a recording with the code as it is now, from the remembered state and in the recorded
order. It says whether every scan decides the same:

```bash
dotelm replay recordings/2026-12-23T08-40-56-949.recording.jsonl --project . --logic Tank.scan
```

```text
The logic decides the same in all 38 scans.
```

Otherwise it stops at the first scan that differs and shows the state before it, its inputs, what the program decided then
and what it decides now:

```text
Scan 6 at 2026-12-23T08:40:06.000Z differs.
State before: { filling = False, heating = False }
Inputs: { level = 55, stopPressed = False, temperature = 50 }
then: { heater = True, inlet = True }
now: { heater = True, inlet = False }
```

A scan whose logic now faults says which scan, its state and inputs, and the fault's text and place. A scan that was
recorded without outputs and now decides something says `the recorded program failed here; now it decides` with the
outputs. The logic must exist in the project and have the type `inputs -> state -> ( state, outputs )`. A missing or
malformed recording, an unknown logic or a recorded value that cannot be written in the logic's module is one sentence
and exit 2. Exit 0 means the same decisions, exit 1 a difference or fault.

## The equipment

`plant/` is a library of the project: `Plant.elm` declares what can be read and written, and `Plant.fs` does it in .NET.
`IPlant` is what the equipment can do. Replace `PretendPlant` by a class that talks to yours, and give that class in
`Plant.Services`. Keep decisions out of it, because nothing is proved about .NET code.

Equipment that speaks Modbus TCP needs no such library: see [modbus.md](modbus.md).

## Trying it without equipment

`Control.simulate` runs the same logic against a pretend machine, in an ordinary Elm test. You say what the machine does
with the outputs and what its sensors read. [The example's tests](../builtin/new/control/tests/Spec.elm) fill and heat an
empty tank this way.

## What it cannot do

- When the computer or its power fails, or after `kill -9`, nothing here can write outputs. The equipment
  needs a watchdog of its own that makes it safe when no output arrives.
- A write that takes longer than `limit` gets as long once more. Then it is told to stop, gets that time a last time, and
  the safe outputs are written. If it reaches the equipment later still, it can undo them.
- This is not certified for protecting people. Emergency stops belong in hardware made for that.
- .NET gives no hard guarantee about time. Use it for scans of tens of milliseconds or more.
