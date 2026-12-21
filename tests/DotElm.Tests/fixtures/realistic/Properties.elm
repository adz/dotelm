module Realistic exposing (..)


small n =
    n >= 0 && n <= 1000


bounded n =
    n >= -1000 && n <= 1000


type Phase
    = Draft
    | Published
    | Archived


type alias Stock =
    { available : Int, reserved : Int }


lawStockReserve : Int -> Stock -> Bool
lawStockReserve n stock =
    if small n && small stock.available && small stock.reserved && n <= stock.available then
        let
            after =
                { available = stock.available - n, reserved = stock.reserved + n }
        in
        after.available + after.reserved == stock.available + stock.reserved

    else
        True


lawStockRelease : Int -> Stock -> Bool
lawStockRelease n stock =
    if small n && small stock.available && small stock.reserved && n <= stock.reserved then
        let
            after =
                { available = stock.available + n, reserved = stock.reserved - n }
        in
        after.available >= stock.available && after.reserved >= 0

    else
        True


lawSaturatingCounter : Int -> Bool
lawSaturatingCounter n =
    not (small n) || min 1000 (n + 1) <= 1000


lawClosedStaysClosed : Bool -> Bool -> Bool
lawClosedStaysClosed closed close =
    not closed || (closed || close)


lawPhaseNeverReturns : Phase -> Bool
lawPhaseNeverReturns phase =
    let
        next =
            case phase of
                Draft ->
                    Published

                Published ->
                    Archived

                Archived ->
                    Archived
    in
    phase /= Draft || next /= Draft


lawCounterRises : Int -> Bool
lawCounterRises n =
    not (small n) || n + 1 > n


lawDebitCredit : Int -> Int -> Int -> Bool
lawDebitCredit amount debit credit =
    not (small amount && small debit && small credit) || (debit - amount) + (credit + amount) == debit + credit


lawFieldsConsistent : Int -> Bool
lawFieldsConsistent n =
    not (small n) || { cents = n * 100, units = n }.cents == n * 100


lawClampLow : Int -> Bool
lawClampLow n =
    max 0 n >= 0


lawClampHigh : Int -> Bool
lawClampHigh n =
    min 1000 n <= 1000


lawClampIdempotent : Int -> Bool
lawClampIdempotent n =
    max 0 (min 1000 (max 0 (min 1000 n))) == max 0 (min 1000 n)


lawPriceQuantity : Int -> Int -> Bool
lawPriceQuantity price quantity =
    not (small price && small quantity) || price * quantity >= 0


lawDiscount : Int -> Int -> Bool
lawDiscount price discount =
    not (small price && small discount && discount <= price) || price - discount >= 0


lawInvoiceParts : Int -> Int -> Bool
lawInvoiceParts net tax =
    not (small net && small tax) || (net + tax) - tax == net


lawWindow : Int -> Int -> Bool
lawWindow start length =
    not (small start && small length) || start + length >= start


lawSwapFields : Int -> Bool -> Bool
lawSwapFields count enabled =
    Tuple.first ( enabled, count ) == enabled && Tuple.second ( enabled, count ) == count


lawOptionalValue : Maybe Int -> Bool
lawOptionalValue value =
    Maybe.map (\n -> n) value == value


lawOptionalNonnegative : Maybe Int -> Bool
lawOptionalNonnegative value =
    case Maybe.map (max 0) value of
        Just n ->
            n >= 0

        Nothing ->
            True


lawResultPassThrough : Result Bool Int -> Bool
lawResultPassThrough value =
    Result.map (\n -> n) value == value


lawTransferRoundTrip : Int -> Int -> Bool
lawTransferRoundTrip balance amount =
    not (bounded balance && small amount) || balance - amount + amount == balance


lawNegationRoundTrip : Int -> Bool
lawNegationRoundTrip n =
    not (bounded n) || negate (negate n) == n


lawAbsoluteBound : Int -> Bool
lawAbsoluteBound n =
    not (bounded n) || abs n <= 1000


lawOrdering : Int -> Int -> Bool
lawOrdering a b =
    a <= b || b < a


lawNonnegativeSquare : Int -> Bool
lawNonnegativeSquare n =
    not (bounded n) || n * n >= 0


lawAreaCommutes : Int -> Int -> Bool
lawAreaCommutes width height =
    not (small width && small height) || width * height == height * width


lawBadWithdrawal : Int -> Int -> Bool
lawBadWithdrawal balance amount =
    not (small balance && small amount) || balance - amount >= 0


lawBadUpperLimit : Int -> Bool
lawBadUpperLimit n =
    not (small n) || n + 1 <= 1000


lawBadZeroDiscount : Int -> Bool
lawBadZeroDiscount n =
    not (small n) || n - 1 >= 0


lawBadArea : Int -> Int -> Bool
lawBadArea a b =
    not (small a && small b) || a * b < 999999


lawBadOverflow : Int -> Bool
lawBadOverflow n =
    n + 1 > n


lawBadNegate : Int -> Bool
lawBadNegate n =
    negate (negate n) == n


lawBadOptional : Maybe Int -> Bool
lawBadOptional value =
    Maybe.withDefault 0 value >= 0
