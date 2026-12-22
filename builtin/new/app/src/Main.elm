module Main exposing (main)

import Order
import Task
import Terminal


main : Terminal.Command
main =
    Terminal.command
        (Terminal.arguments
            |> Task.andThen (answer >> Terminal.write)
            |> Task.map (\_ -> 0)
        )


answer : List String -> String
answer arguments =
    case List.map String.toInt arguments of
        [ Just price ] ->
            "With delivery: " ++ String.fromInt (Order.withDelivery price) ++ " cents\n"

        _ ->
            "Give a price in cents, such as: dotelm run --project . -- 4200\n"
