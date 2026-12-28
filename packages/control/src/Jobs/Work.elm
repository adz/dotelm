foreign module Jobs.Work exposing (Queue, Shared, get, put, queue, set, shared, take, timeout, together)

import Task exposing (Task)


type Shared value


type Queue value


together : List (Task x ()) -> Task x ()


timeout : Int -> x -> Task x a -> Task x a


shared : value -> Task x (Shared value)


get : Shared value -> Task x value


set : Shared value -> value -> Task x ()


queue : Int -> Task x (Queue value)


put : Queue value -> value -> Task x ()


take : Queue value -> Task x ( List value, Int )
