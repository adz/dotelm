module Rules exposing (..)

import Account exposing (Msg(..))


type alias A =
    { balance : Int, limit : Int }


sane : A -> Bool
sane a =
    a.limit >= 0 && a.limit <= 1000000 && a.balance >= -a.limit && a.balance <= 2000000000


trueWithdrawKeeps : Int -> A -> Bool
trueWithdrawKeeps n a =
    not (sane a) || sane (Account.withdraw n a)


trueDepositKeeps : Int -> A -> Bool
trueDepositKeeps n a =
    not (sane a) || sane (Account.deposit n a)


falseBadWithdraw : Int -> A -> Bool
falseBadWithdraw n a =
    not (sane a) || sane (Account.badWithdraw n a)


falseRaiseBreaks : Msg -> A -> Bool
falseRaiseBreaks m a =
    not (sane a) || sane (Tuple.first (Account.update m a))


trueUpdateButRaise : Msg -> A -> Bool
trueUpdateButRaise m a =
    case m of
        Raise _ ->
            True

        _ ->
            not (sane a) || sane (Tuple.first (Account.update m a))


falseAbs : Int -> Bool
falseAbs n =
    abs n >= 0


falseNegate : Int -> Bool
falseNegate n =
    negate (negate n) == n


falseHalf : Int -> Bool
falseHalf n =
    Account.half n * 2 == n


trueSwap : Int -> Bool -> Bool
trueSwap a b =
    Account.swap (Account.swap ( a, b )) == ( a, b )


falseMagic : Int -> Bool
falseMagic n =
    n /= 123456789012345


falsePairMagic : Int -> Int -> Bool
falsePairMagic a b =
    not (a == b + 987654321 && b == 5555555555)


falseLazy : Int -> Bool
falseLazy n =
    (n + 1 > n) || True


falseMaybe : Maybe Int -> Bool
falseMaybe m =
    Maybe.withDefault 1 (Maybe.map (\x -> x * 2) m) /= 246913578


notProvableListSum : List Int -> Bool
notProvableListSum xs =
    List.length (List.map (\x -> x) xs) == List.length xs


falseShort : List Int -> Bool
falseShort xs =
    List.length xs < 4


falseMul : Int -> Int -> Bool
falseMul a b =
    not (a > 1 && b > 1 && a < 5000 && b < 5000 && a * b == 1022117)
