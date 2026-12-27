module LowTests exposing (counting, positives, random, smallest)

import Expect
import Fuzz
import Low
import Samples
import Test exposing (Test)


smallest : Test
smallest =
    Test.describe "smaller"
        [ Test.test "the first" (\_ -> Low.smaller 1 2 |> Expect.equal 1)
        , Test.test "the other" (\_ -> Low.smaller 3 2 |> Expect.equal 2)
        ]


counting : Test
counting =
    Test.test "three items" (\_ -> Low.count Samples.three |> Expect.equal 3)


positives : Test
positives =
    Test.test "none is below 1" (\_ -> Low.positive Samples.three |> Expect.equal True)


random : Test
random =
    Test.fuzz Fuzz.int "at least 5" (\given -> Low.atLeast 5 given |> Expect.atLeast 5)


unused : Test
unused =
    Test.test "nobody runs it" (\_ -> Expect.pass)
