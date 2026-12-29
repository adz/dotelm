module Main exposing (main)

import Order
import Task
import Terminal


main : Terminal.Command
main =
    needs Terminal
    Terminal.command <|
        do
            arguments <- Terminal.arguments
            Terminal.write (answer arguments)
            Task.succeed 0


answer : List String -> String
answer arguments =
    case List.map String.toInt arguments of
        [ Just price ] ->
            $"With delivery: {Order.withDelivery price} cents\n"

        _ ->
            "Give a price in cents, such as: dotelm run --project . -- 4200\n"
