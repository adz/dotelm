module Control exposing (Loop, run, simulate)

{-| Runs control logic as a PLC does: read the inputs, work out the outputs, write them, at a fixed interval.

@docs Loop, run, simulate

-}

import Control.Loop
import Task exposing (Task)


{-| What a controller is made of.

  - `every` is the time from one scan to the next, and `limit` the longest that one scan may take, both in milliseconds.
  - `keep` is for how many milliseconds the last scans are remembered. After a fault they are saved in the folder
    `recordings`, which holds the last ten. With 0 nothing is remembered or saved.
  - `scan` is the logic. It only calculates: nothing but `run` writes outputs.
  - `safe` are the outputs that can do no harm.

-}
type alias Loop inputs state outputs =
    { every : Int
    , limit : Int
    , keep : Int
    , read : Task String inputs
    , scan : inputs -> state -> ( state, outputs )
    , write : outputs -> Task String ()
    , safe : outputs
    , start : state
    }


{-| Writes the safe outputs, then scans for ever. When reading, the logic or writing fails or takes longer than the
limit, it writes the safe outputs and fails with what went wrong. When it is stopped it writes them too.

To start again after a fault, wait a moment and run it again, with `Task.onError` and `Process.sleep`.

-}
run : Loop inputs state outputs -> Task String ()
run loop =
    Control.Loop.run loop


{-| The first scans of the logic against a pretend machine, without time or hardware: what each scan read and wrote.

`sense` says what the inputs would read, and `react` what the machine does with the outputs until the next scan.

-}
simulate :
    { react : outputs -> machine -> machine
    , sense : machine -> inputs
    , scan : inputs -> state -> ( state, outputs )
    , start : state
    }
    -> Int
    -> machine
    -> List ( inputs, outputs )
simulate plan count machine =
    simulateFrom plan plan.start count machine []


simulateFrom :
    { react : outputs -> machine -> machine
    , sense : machine -> inputs
    , scan : inputs -> state -> ( state, outputs )
    , start : state
    }
    -> state
    -> Int
    -> machine
    -> List ( inputs, outputs )
    -> List ( inputs, outputs )
simulateFrom plan state count machine done =
    if count <= 0 then
        List.reverse done

    else
        let
            inputs =
                plan.sense machine

            ( next, outputs ) =
                plan.scan inputs state
        in
        simulateFrom plan next (count - 1) (plan.react outputs machine) (( inputs, outputs ) :: done)
