module Score exposing (Colour(..), limit, ping, pong, score)


type Colour
    = Red
    | Green


score : Colour -> Int
score colour =
    ensures result >= 0
    case colour of
        Red ->
            3

        Green ->
            4


limit : Int
limit =
    if score Red > 5 then
        1

    else
        2


{-| Never ends: each promise may only be proved from the other one.
-}
ping : Int -> Int
ping number =
    ensures result == 7
    pong number


pong : Int -> Int
pong number =
    ensures result == 7
    ping number
