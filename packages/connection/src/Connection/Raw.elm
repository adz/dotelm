foreign module Connection.Raw exposing (Connection, close, passed, receive, send, tcp)

import Task exposing (Task)


type Connection


tcp : String -> Int -> Int -> Task String Connection


receive : Int -> Connection -> Task String (List Int)


send : Int -> List Int -> Connection -> Task String ()


close : Connection -> Task x ()


{-| The milliseconds since some moment, which setting the computer's clock does not change.
-}
passed : Task x Int
