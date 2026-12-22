foreign module Plant exposing (level, setHeater, setInlet, temperature)

import Task exposing (Task)


{-| How full the tank is, from 0 to 100.
-}
level : Task String Int


{-| In degrees.
-}
temperature : Task String Int


setHeater : Bool -> Task String ()


setInlet : Bool -> Task String ()
