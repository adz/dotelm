module DotElm.Snapshot exposing (text)

{-| Compares what a test makes with a file that you approved.

@docs text

-}

import Elm.Kernel.Test
import Expect exposing (Expectation)


{-| Passes when the content is the same as the approved file with this name. `dotelm approve` writes the file.
-}
text : String -> String -> Expectation
text name content =
    if Elm.Kernel.Test.record name content then
        Expect.pass

    else
        Expect.fail "Snapshots are compared by dotelm test."
