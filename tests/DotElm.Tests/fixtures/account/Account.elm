module Account exposing (Account, Msg(..), badWithdraw, balance, deposit, half, limit, open, swap, update, withdraw)


type Account
    = Account { balance : Int, limit : Int }


type Msg
    = Deposit Int
    | Withdraw Int
    | Raise Int
    | Noop


open : Int -> Account
open l =
    Account { balance = 0, limit = max 0 (min 1000000 l) }


balance : Account -> Int
balance (Account a) =
    a.balance


limit : Account -> Int
limit (Account a) =
    a.limit


ok : Int -> Bool
ok n =
    n > 0 && n <= 1000000


withdraw : Int -> { balance : Int, limit : Int } -> { balance : Int, limit : Int }
withdraw n a =
    if ok n && a.balance - n >= -a.limit then
        { a | balance = a.balance - n }

    else
        a


badWithdraw : Int -> { balance : Int, limit : Int } -> { balance : Int, limit : Int }
badWithdraw n a =
    if a.balance + a.limit >= n then
        { a | balance = a.balance - n }

    else
        a


deposit : Int -> { balance : Int, limit : Int } -> { balance : Int, limit : Int }
deposit n a =
    if ok n && a.balance < 1000000000 then
        { a | balance = a.balance + n }

    else
        a


update : Msg -> { balance : Int, limit : Int } -> ( { balance : Int, limit : Int }, Cmd Msg )
update msg a =
    case msg of
        Deposit n ->
            ( deposit n a, Cmd.none )

        Withdraw n ->
            ( withdraw n a, Cmd.none )

        Raise n ->
            ( { a | limit = n }, Cmd.none )

        Noop ->
            ( a, Cmd.none )


half : Int -> Int
half n =
    n // 2


swap : ( a, b ) -> ( b, a )
swap ( x, y ) =
    ( y, x )
