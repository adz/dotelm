module Counter exposing (Counter, new, value)


type Counter =
    invariant (Counter count) -> count >= 0
    | Counter Int


new : Int -> Counter
new count =
    requires count >= 0
    Counter count


value : Counter -> Int
value (Counter count) =
    ensures result >= 0
    count
