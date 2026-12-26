# Jobs

In the package dotelm/control. To use it: `dotelm install dotelm/control`

Several loops and jobs in one program, and what goes between them.

## together

```elm
together : List (Task x ()) -> Task x ()
```

Does all of it at the same time, such as loops with intervals of their own and jobs beside them. When one fails the
others are stopped, so every loop makes its outputs safe, and the whole fails. To let the others go on, handle the
failure of the one with `Task.onError`.

## repeat

```elm
repeat : Int -> Task x () -> Task x ()
```

Does some work again and again, for work that is in no hurry. It waits so many milliseconds after each time.

## timeout

```elm
timeout : Int -> x -> Task x a -> Task x a
```

Fails with the error you give when the work takes longer than so many milliseconds:

    Meter.read |> Jobs.timeout 2000 "the meter does not answer"

The work is told to stop, and has a second to close what it has open. What it already did stays done, so a write that
was too late may still have reached the device.

## Shared

```elm
type alias Shared value =
    Jobs.Work.Shared value
```

A value that every loop and job can see.

## shared

```elm
shared : value -> Task x (Shared value)
```

A new one, with its first value.

## get

```elm
get : Shared value -> Task x value
```

The value as it is now.

## set

```elm
set : Shared value -> value -> Task x ()
```

Gives it another value: `Meter.read |> Task.andThen (Jobs.set energy)`.

## Queue

```elm
type alias Queue value =
    Jobs.Work.Queue value
```

Values on their way from a loop to a job, such as readings for a message queue.

## queue

```elm
queue : Int -> Task x (Queue value)
```

A queue that holds at most so many values, from 1 to a million.

## put

```elm
put : Queue value -> value -> Task x ()
```

Puts one in, and never waits. When the queue is full the oldest value is lost.

## take

```elm
take : Queue value -> Task x { values : List value, lost : Int }
```

Waits until there is something, and takes all of it, the oldest first. `lost` is how many did not fit since the last
time. The values are only in memory: what was not taken is gone when the program ends.
