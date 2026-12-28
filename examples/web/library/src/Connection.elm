foreign module Connection exposing (Connection, closing, connect, perform)

import Sqlite
import Task exposing (Task)


{-| One connection to the database. It is closed with the work in `closing` around it, and never outlives its process.
What is not committed by then is undone.
-}
type Connection


connect : Task String Connection


{-| Runs a statement. SQLite says what went wrong, if anything, and whether a transaction is open afterwards.
-}
perform : Connection -> String -> List Sqlite.Value -> Task x ( Maybe String, Bool )


closing : Task x a -> Task x a
