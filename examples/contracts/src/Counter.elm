module Counter exposing (increment, next)


increment : Int -> Int
increment number =
    requires number < 9223372036854775807
    ensures result > number
    number + 1


next : Int -> Int
next number =
    if number < 9223372036854775807 then
        increment number

    else
        number
