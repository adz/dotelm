module Order exposing (withDelivery)

{-| What an order costs, in cents. Everything here only calculates.
-}


{-| Delivery costs 5.00. An order of 50.00 or more, or an empty one, has none.
-}
withDelivery : Int -> Int
withDelivery price =
    if price > 0 && price < 5000 then
        price + 500

    else
        price
