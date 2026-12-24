module Meanings exposing (Gift, Meanings, Operator(..))

{-| What the library catalog says about particular functions, for making programs.
-}

import Checked exposing (ModuleId, Scheme, TypeName)
import Dict exposing (Dict)


{-| `StopsAt` needs no right side when the left one has this value. The other two apply the function on that side.
-}
type Operator
    = StopsAt Bool
    | AppliesLeft
    | AppliesRight


{-| An external that is also given functions or constructors, before its own arguments. A constructor with a record in
it takes the fields instead, in the order of their names, because libraries cannot make records. `scheme` has the
gifts. A function is of the module that uses the external, or of another. With `named`, the module's name comes
first of all.
-}
type alias Gift =
    { scheme : Scheme, functions : List ( Maybe ModuleId, String ), named : Bool }


{-| Gifts go by the external's name.
-}
type alias Meanings =
    { operators : Dict TypeName Operator, gifts : Dict String Gift }
