foreign module Control.Loop exposing (run)

import Task exposing (Task)


run :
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
    -> Task String ()
