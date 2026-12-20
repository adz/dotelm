module Counter exposing (increment, next)

import Contract exposing (Contract)


increment : Int -> Int
increment n =
    n + 1


incrementContract : Contract
incrementContract =
    Contract.for1 increment
        { requires = \n -> n < 9223372036854775807
        , ensures = \n result -> result > n
        }


next : Int -> Int
next n =
    if n < 9223372036854775807 then
        increment n

    else
        n
