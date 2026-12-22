module OrderChecks exposing (deliveryIsFiveOrNothing)

import Order


deliveryIsFiveOrNothing : Int -> Bool
deliveryIsFiveOrNothing price =
    let
        paid =
            Order.withDelivery price
    in
    if price > 0 && price < 5000 then
        paid == price + 500

    else
        paid == price
