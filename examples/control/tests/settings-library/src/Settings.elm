foreign module Settings exposing (limits, recipe)

import Task exposing (Task)


{-| Limits from the plant, made valid by the given function.
-}
limits : (Int -> Int -> a) -> Task String a


{-| The recipe asked for next.
-}
recipe : Task String Int
