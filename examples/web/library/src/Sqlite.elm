foreign module Sqlite exposing (Value, asInt, asText, change, int, null, query, text)

import Task exposing (Task)


{-| A value in a column, or for a place in a statement: `?1` is the first one given, `?2` the second.
-}
type Value


int : Int -> Value
int =
    pure


text : String -> Value
text =
    pure


null : Value
null =
    pure


asInt : Value -> Maybe Int
asInt =
    pure


asText : Value -> Maybe String
asText =
    pure


{-| The rows of a query. SQLite's own message becomes the error.
-}
query : (String -> problem) -> String -> List Value -> Task problem (List (List Value))


{-| How many rows a statement changed.
-}
change : (String -> problem) -> String -> List Value -> Task problem Int
