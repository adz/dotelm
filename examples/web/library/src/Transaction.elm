module Transaction exposing (Statement, run)

{-| Statements that all happen, or none of them. The order of the calls is decided and proved in `Transaction.Protocol`.
-}

import Connection exposing (Connection)
import Sqlite
import Task exposing (Task)
import Transaction.Protocol as Protocol exposing (Op(..), Outcome(..), Phase)


type alias Statement =
    { sql : String, values : List Sqlite.Value }


{-| The error is SQLite's message for the statement that failed.
-}
run : (String -> problem) -> List Statement -> Task problem ()
run problem statements =
    needs Connection
    Connection.connect
        |> Task.andThen (\connection -> perform connection (Protocol.start statements))
        |> Task.andThen result
        |> Connection.closing
        |> Task.mapError problem


perform : Connection -> Phase Statement -> Task x Outcome
perform connection phase =
    case ( Protocol.op phase, phase ) of
        ( Just call, _ ) ->
            request connection call
                |> Task.andThen (\reply -> perform connection (Protocol.next reply phase))

        ( Nothing, Protocol.Ended outcome ) ->
            Task.succeed outcome

        ( Nothing, _ ) ->
            Task.succeed (Broken "the transaction stopped halfway")


request : Connection -> Op Statement -> Task x Protocol.Reply
request connection call =
    Task.map (\( problem, open ) -> { problem = problem, open = open }) <|
        case call of
            Begin ->
                Connection.perform connection "begin immediate" []

            Execute { sql, values } ->
                Connection.perform connection sql values

            Commit ->
                Connection.perform connection "commit" []

            Rollback ->
                Connection.perform connection "rollback" []


result : Outcome -> Task String ()
result outcome =
    case outcome of
        Committed ->
            Task.succeed ()

        Undone problem ->
            Task.fail problem

        Broken problem ->
            Task.fail problem
