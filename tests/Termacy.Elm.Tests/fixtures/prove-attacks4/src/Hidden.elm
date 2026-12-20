module Hidden exposing (bump, hidden, hiddenFrom)


bump : Int -> Int
bump n =
    requires n >= 0 && n < 100
    ensures result == n + 1
    n + 1


{-| BROKEN: the first call gets -1; the second gets 0 and is fine. -}
hidden : Int
hidden =
    bump -1 |> bump


{-| BROKEN for n = -1 in the first call only. -}
hiddenFrom : Int -> Int
hiddenFrom n =
    requires n >= -1 && n < 50
    n |> bump |> bump
