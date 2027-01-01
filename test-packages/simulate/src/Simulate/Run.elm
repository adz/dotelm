foreign module Simulate.Run exposing (powerCutDuring, run)

import Task exposing (Task)


run : Task String () -> String
run =
    pure


powerCutDuring : List (Task x a) -> Task x (List a)
