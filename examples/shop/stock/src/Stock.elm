foreign module Stock exposing (reserve)

import Task exposing (Task)


{-| Sets some of a product aside and gives how many are left, or says that there are too few.
-}
reserve : { name : String, count : Int } -> Task String Int
