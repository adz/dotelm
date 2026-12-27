module Top exposing (level, percent, total)

import Middle


percent : Int -> Int
percent given =
    ensures result <= 100
    Middle.between 0 100 given


level : Int -> Int
level given =
    if percent given > 50 then
        2

    else
        1


total : List Int -> List Int -> Int
total first second =
    Middle.bothCounts first second
