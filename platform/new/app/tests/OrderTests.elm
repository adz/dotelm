module OrderTests exposing (suite)

import Expect
import Order
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Order"
        [ test "a small order pays for delivery" <|
            \_ -> Order.withDelivery 4999 |> Expect.equal 5499
        , test "delivery is free from 50.00" <|
            \_ -> Order.withDelivery 5000 |> Expect.equal 5000
        ]
