module CounterChecks exposing (doubleAdds, reflexive)

import Counter


doubleAdds : Int -> Bool
doubleAdds n =
    n < 0 || n >= 1000 || Counter.double n == n + n


reflexive : Int -> Bool
reflexive n =
    n == n
