module Spec exposing (suite)

import Expect
import Fuzz
import Test exposing (describe, fuzz, fuzz2, test)


suite =
    describe "upstream API"
        [ test "equal" (\_ -> Expect.equal [ 1, 2 ] [ 1, 2 ])
        , test "all" (\_ -> Expect.all [ Expect.greaterThan 0, Expect.lessThan 3 ] 2)
        , test "within" (\_ -> Expect.within (Expect.Absolute 0.01) 1.0 (0.5 + 0.5))
        , fuzz Fuzz.int "fuzz" (\value -> Expect.equal value value)
        , fuzz2 (Fuzz.intRange 0 20)
            (Fuzz.intRange 0 20)
            "fuzz2"
            (\left right -> Expect.equal (left + right) (right + left))
        ]
