module Kept exposing (work)

{-| A function without a type takes any record with these fields, and another function keeps one of them.
-}


type Step state result
    = More state
    | Done result


type Reader result
    = Reader (Int -> result)


step { left, found } =
    if left > 0 then
        Reader (\byte -> More { left = left - 1, found = found * 10 + byte })

    else
        Reader (\_ -> Done found)


run : (state -> Reader (Step state result)) -> state -> result
run next state =
    let
        (Reader read) =
            next state
    in
    case read 7 of
        More after ->
            run next after

        Done result ->
            result


work : String
work =
    String.fromInt (run step { left = 3, found = 1 })
