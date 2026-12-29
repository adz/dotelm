module Shop exposing (Line, Order(..), checkout, cost, dearest, describe, largest, total)

import Money exposing (Currency)
import Stock
import Task exposing (Task)


type alias Line =
    { name : String, pence : Int, count : Int }


type Order
    = Empty
    | Order (List Line)


lines : Order -> List Line
lines order =
    case order of
        Empty ->
            []

        Order found ->
            found


cost : Line -> Int
cost line =
    line.pence * line.count


total : Order -> Int
total order =
    List.sum (List.map cost (lines order))


dearest : Order -> Maybe Line
dearest order =
    lines order |> List.sortBy cost |> List.reverse |> List.head


{-| Something worked out when the program starts, which a caller does not have to know.
-}
largest : Int
largest =
    List.foldl max 0 (List.range 1 100)


describe : Currency -> Order -> String
describe currency order =
    if total order == 0 then
        "nothing"

    else
        String.fromInt (List.length (lines order)) ++ " lines, " ++ Money.write currency (total order)


{-| Reserves every line in turn, and stops at the first that cannot be.
-}
checkout : Currency -> Order -> Task String String
checkout currency order =
    lines order
        |> List.map (\line -> Stock.reserve { name = line.name, count = min largest line.count })
        |> Task.sequence
        |> Task.map (\left -> describe currency order ++ ", leaving " ++ String.join " and " (List.map String.fromInt left))
