module Jobs exposing
    ( together, repeat
    , timeout
    , Shared, shared, get, set
    , Queue, queue, put, take
    )

{-| Several loops and jobs in one program, and what goes between them.


# At the same time

@docs together, repeat


# Not too long

@docs timeout


# The latest value

@docs Shared, shared, get, set


# Every value

@docs Queue, queue, put, take

-}

import Jobs.Work
import Process
import Task exposing (Task)


{-| Does all of it at the same time, such as loops with intervals of their own and jobs beside them. When one fails the
others are stopped, so every loop makes its outputs safe, and the whole fails. To let the others go on, handle the
failure of the one with `Task.onError`.
-}
together : List (Task x ()) -> Task x ()
together =
    needs Jobs
    Jobs.Work.together


{-| Does some work again and again, for work that is in no hurry. It waits so many milliseconds after each time.
-}
repeat : Int -> Task x () -> Task x ()
repeat milliseconds work =
    needs Process
    work
        |> Task.andThen (\_ -> Process.sleep (toFloat milliseconds))
        |> Task.andThen (\_ -> repeat milliseconds work)


{-| Fails with the error you give when the work takes longer than so many milliseconds:

    Meter.read |> Jobs.timeout 2000 "the meter does not answer"

The work is told to stop, and has a second to close what it has open. What it already did stays done, so a write that
was too late may still have reached the device.

-}
timeout : Int -> x -> Task x a -> Task x a
timeout =
    needs Jobs
    Jobs.Work.timeout


{-| A value that every loop and job can see.
-}
type alias Shared value =
    Jobs.Work.Shared value


{-| A new one, with its first value.
-}
shared : value -> Task x (Shared value)
shared =
    needs Jobs
    Jobs.Work.shared


{-| The value as it is now.
-}
get : Shared value -> Task x value
get =
    needs Jobs
    Jobs.Work.get


{-| Gives it another value: `Meter.read |> Task.andThen (Jobs.set energy)`.
-}
set : Shared value -> value -> Task x ()
set =
    needs Jobs
    Jobs.Work.set


{-| Values on their way from a loop to a job, such as readings for a message queue.
-}
type alias Queue value =
    Jobs.Work.Queue value


{-| A queue that holds at most so many values, from 1 to a million.
-}
queue : Int -> Task x (Queue value)
queue =
    needs Jobs
    Jobs.Work.queue


{-| Puts one in, and never waits. When the queue is full the oldest value is lost.
-}
put : Queue value -> value -> Task x ()
put =
    needs Jobs
    Jobs.Work.put


{-| Waits until there is something, and takes all of it, the oldest first. `lost` is how many did not fit since the last
time. The values are only in memory: what was not taken is gone when the program ends.
-}
take : Queue value -> Task x { values : List value, lost : Int }
take from =
    needs Jobs
    Jobs.Work.take from
        |> Task.map (\( values, lost ) -> { values = values, lost = lost })
