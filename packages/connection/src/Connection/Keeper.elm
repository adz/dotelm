foreign module Connection.Keeper exposing (ask)

import Task exposing (Task)


ask : String -> Int -> Int -> List Int -> (List Int -> Maybe (Result String answer)) -> Task String answer
