foreign module Simulate.Run exposing (powerCutDuring, run)

import Task exposing (Task)


run : Task String () -> String
run =
    pure "The task runs in a world of its own, with its own clock and disk, and ends the same way each time"


powerCutDuring : List (Task x a) -> Task x (List a)
