module Counter exposing (clamp, double)


double : Int -> Int
double n =
    requires n >= 0 && n < 1000
    ensures result >= n
    n + n


clamp : Int -> Int
clamp n =
    requires n >= 0
    ensures n >= 0
    if n > 10 then
        10

    else
        n
