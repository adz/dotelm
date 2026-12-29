module Account exposing (Account, balance, deposit, fromInt)

import Validation


type Account =
    invariant (Account amount) -> amount >= 0
    invariant (Account amount) -> amount <= 1000
    | Account Int


nonnegative : Account -> Bool
nonnegative (Account amount) =
    amount >= 0


capped : Account -> Bool
capped (Account amount) =
    amount <= 1000


fromInt : Int -> Maybe Account
fromInt amount =
    Validation.check [ nonnegative, capped ] (Account amount)


balance : Account -> Int
balance (Account amount) =
    amount


deposit : Int -> Account -> Account
deposit amount account =
    case account of
        Account current ->
            if amount > 0 && amount <= 1000 - current then
                Account (current + amount)

            else
                account
