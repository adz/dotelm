# Control

In the package dotelm/control. To use it: `dotelm install dotelm/control`

Runs control logic as a PLC does: read the inputs, work out the outputs, write them, at a fixed interval.

    main : Task String ()
    main =
        Control.run
            { every = 100
            , limit = 50
            , keep = 0
            , read = Plant.level
            , scan = Tank.scan
            , write = Plant.setHeater
            , safe = False
            , down = \_ -> []
            , retry = 1000
            , start = Tank.start
            }

## run

```elm
run : Loop inputs state outputs -> Task String ()
```

Writes the safe outputs, then scans for ever. When reading or writing fails or takes longer than the limit, it goes
`down` to the safe outputs, says what went wrong, and tries again after `retry`.

When the logic itself fails or takes too long, or `retry` is 0, it makes the outputs safe and ends with what went wrong.
When it is stopped it makes them safe too.

## Loop

```elm
type alias Loop inputs state outputs =
    { every : Int
    , limit : Int
    , keep : Int
    , read : Task String inputs
    , scan : inputs -> state -> ( state, outputs )
    , write : outputs -> Task String ()
    , safe : outputs
    , down : outputs -> List outputs
    , retry : Int
    , start : state
    }
```

The record that [`Control.run`](#run) takes. You only need its name for a type annotation.

  - `every` is the time from one scan to the next, and `limit` the longest that one scan may take, both in milliseconds.
  - `keep` is for how many milliseconds the last scans are remembered. After a fault they are saved in the folder
    `recordings`, which holds the last ten. With 0 nothing is remembered or saved.
  - `scan` is the logic. It only calculates: nothing but `run` writes outputs.
  - `safe` are the outputs that can do no harm.
  - `down` gives the steps before the safe outputs, from the last ones that were written: `[ { last | pump = False } ]`
    when the pump must stop before the valve closes. With `\_ -> []` there are none.
  - `retry` is how many milliseconds to wait after reading or writing failed or took too long. Then it goes on from the
    state it had. With 0 the loop ends instead.

## simulate

```elm
simulate : { react : outputs -> machine -> machine , sense : machine -> inputs , scan : inputs -> state -> ( state, outputs ) , start : state } -> Int -> machine -> List ( inputs, outputs )
```

The first scans of the logic against a pretend machine, without time or hardware: what each scan read and wrote.

`sense` says what the inputs would read, and `react` what the machine does with the outputs until the next scan.

## now

```elm
now : Task x Int
```

The milliseconds that have passed since some moment before the program began. Setting the computer's clock does not
change it. Read it with the inputs, and the logic can decide by it when to ask a device and when to give up.

## Question

```elm
type alias Question answer =
    Control.Question.Question answer
```

A place for one question to a slow device at a time, and for its answer.

## question

```elm
question : Task x (Question answer)
```

A new place, without a question.

## ask

```elm
ask : Question answer -> Task String answer -> Task String ()
```

Starts some work beside the loop and does not wait for it: `Meter.read |> Control.ask meter`. For `write`.

A question that is still open in the same place is stopped first, and its answer never comes. When the loop ends, open
questions are stopped before the safe outputs are written. So use it for reading, not for outputs.

## answer

```elm
answer : Question answer -> Task String (Maybe (Result String answer))
```

The answer, once, in the first scan after it came. For `read`. A failure is an answer too.
