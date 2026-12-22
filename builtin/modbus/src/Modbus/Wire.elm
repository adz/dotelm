foreign module Modbus.Wire exposing (read, write)

import Task exposing (Task)


{-| Host, port, unit, function code, address and count. A bit is 0 or 1.
-}
read : String -> Int -> Int -> Int -> Int -> Int -> Task String (List Int)


{-| Host, port, unit, function code, address and values.
-}
write : String -> Int -> Int -> Int -> Int -> List Int -> Task String ()
