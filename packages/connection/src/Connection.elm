module Connection exposing (Connection, tcp, send, receive, receiveUntil, close)

{-| Sends and receives bytes over TCP, for protocols of your own.

Every number of milliseconds is a limit: when it has passed, the task fails. After a failure, close the connection and
make a new one. Otherwise the rest of a late answer could be taken for the next one.

@docs Connection, tcp, send, receive, receiveUntil, close

-}

import Connection.Raw as Raw
import Task exposing (Task)


type alias Connection =
    Raw.Connection


{-| `tcp "192.168.1.10" 502 1000` connects to that port within a second.
-}
tcp : String -> Int -> Int -> Task String Connection
tcp =
    needs Connection
    Raw.tcp


{-| Sends bytes, each a number from 0 to 255.
-}
send : Int -> List Int -> Connection -> Task String ()
send =
    needs Connection
    Raw.send


{-| The bytes that have arrived, and at least one. TCP doesn't keep what was sent together: this can be a part of a
message, or several. `receiveUntil` waits for a whole one.
-}
receive : Int -> Connection -> Task String (List Int)
receive =
    needs Connection
    Raw.receive


{-| Receives until a function can say what the bytes mean. It gets all bytes so far, and answers `Nothing` while more
have to come. The milliseconds are for everything together, however slowly the bytes come.
-}
receiveUntil : Int -> (List Int -> Maybe (Result String answer)) -> Connection -> Task String answer
receiveUntil limit meaning connection =
    needs Connection
    Raw.passed
        |> Task.andThen (\now -> receiveMore (now + limit) meaning [] connection)


receiveMore : Int -> (List Int -> Maybe (Result String answer)) -> List Int -> Connection -> Task String answer
receiveMore end meaning received connection =
    case meaning received of
        Just (Ok answer) ->
            Task.succeed answer

        Just (Err problem) ->
            Task.fail problem

        Nothing ->
            do
                now <- Raw.passed
                more <- Raw.receive (end - now) connection
                receiveMore end meaning (received ++ more) connection


{-| Closes it. Closing twice does nothing, and connections close by themselves when the program ends.
-}
close : Connection -> Task x ()
close =
    needs Connection
    Raw.close
