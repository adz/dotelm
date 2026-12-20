module Account exposing (Account, balance, deposit, fromInt)

import Rule exposing (Rule)


type Account
    = Account Int


nonnegative : Rule Account
nonnegative (Account amount) =
    amount >= 0


capped : Rule Account
capped (Account amount) =
    amount <= 1000


fromInt : Int -> Maybe Account
fromInt amount =
    Rule.check [ nonnegative, capped ] (Account amount)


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
