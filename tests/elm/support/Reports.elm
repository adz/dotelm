module Reports exposing (broken, reports)

import Expect
import Fuzz
import Main
import Test exposing (Report, describe, fuzz, test)


reports : List Report
reports =
    Test.reports Main.tests


{-| Tests that fail, which the runner must say.
-}
broken : List Report
broken =
    Test.reports
        (describe "Broken"
            [ test "unequal" (\_ -> Expect.equal (Just 1) (Just 2))
            , test "fine" (\_ -> Expect.equal 1 1)
            , fuzz (Fuzz.intRange 0 1000) "small" (\n -> Expect.lessThan 900 n)
            ]
        )
