module TopTests exposing (levels, totals, wrong)

import Expect
import Middle
import Samples
import Test exposing (Test)
import Top


levels : Test
levels =
    Test.describe "level"
        [ Test.test "low" (\_ -> Top.level 10 |> Expect.equal 1)
        , Test.test "high" (\_ -> Top.level 80 |> Expect.equal 2)
        ]


totals : Test
totals =
    Test.test "both lists count" (\_ -> Top.total Samples.three [ 4 ] |> Expect.equal 4)


wrong : Test
wrong =
    Test.test "this one fails from the start" (\_ -> Middle.spare 0 |> Expect.equal 0)
