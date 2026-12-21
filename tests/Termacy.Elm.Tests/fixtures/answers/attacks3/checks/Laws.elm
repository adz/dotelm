module Laws exposing (..)

import Bump exposing (bump, plain)


{-| True.
-}
plainStaysSmall : Int -> Bool
plainStaysSmall n =
    plain n <= 10
