foreign module Sqlite exposing (Value, asInt, asText, change, int, null, query, text)

import Task exposing (Task)


{-| A value in a column, or for a place in a statement: `?1` is the first one given, `?2` the second.
-}
type Value


int : Int -> Value


text : String -> Value


null : Value


asInt : Value -> Maybe Int


asText : Value -> Maybe String


{-| The rows of a query. SQLite's own message becomes the error.
-}
query : (String -> problem) -> String -> List Value -> Task problem (List (List Value))


{-| How many rows a statement changed.
-}
change : (String -> problem) -> String -> List Value -> Task problem Int
