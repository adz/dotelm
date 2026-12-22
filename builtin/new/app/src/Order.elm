module Order exposing (withDelivery)

{-| What an order costs, in cents. Everything here only calculates, so that rules about it can be proved.
-}


{-| Delivery costs 5.00. An order of 50.00 or more, or an empty one, has none.
-}
withDelivery : Int -> Int
withDelivery price =
    ensures result >= price
    ensures result == price || (price > 0 && price < 5000)
    if price > 0 && price < 5000 then
        price + 500

    else
        price
