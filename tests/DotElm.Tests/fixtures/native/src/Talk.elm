module Talk exposing (main)

{-| Asks a device on this computer one thing for each line of its input, over TCP. It is run on .NET and as C, and both
must say the same.
-}

import Connection exposing (Connection)
import Task exposing (Task)
import Terminal


main : Terminal.Command
main =
    Terminal.command
        (Terminal.arguments
            |> Task.andThen
                (\arguments ->
                    case List.filterMap String.toInt arguments of
                        [ port_ ] ->
                            next port_

                        _ ->
                            Task.fail "say the port"
                )
        )


next : Int -> Task String Int
next port_ =
    Terminal.readLine
        |> Task.andThen
            (\line ->
                case line of
                    Just text ->
                        talk port_ text
                            |> Task.onError (\why -> Task.succeed ("failed: " ++ why))
                            |> Task.andThen (\said -> Terminal.writeLine (text ++ ": " ++ said))
                            |> Task.andThen (\_ -> next port_)

                    Nothing ->
                        Task.succeed 0
            )


talk : Int -> String -> Task String String
talk port_ text =
    case text of
        "port 0" ->
            Connection.tcp "127.0.0.1" 0 1000 |> Task.map (\_ -> "connected")

        "nobody" ->
            Connection.tcp "127.0.0.1" 1 1000 |> Task.map (\_ -> "connected")

        "no time" ->
            Connection.tcp "127.0.0.1" port_ 0 |> Task.map (\_ -> "connected")

        _ ->
            Connection.tcp "127.0.0.1" port_ 2000 |> Task.andThen (ask text)


ask : String -> Connection -> Task String String
ask text connection =
    case text of
        "closed here" ->
            Connection.close connection
                |> Task.andThen (\_ -> Connection.close connection)
                |> Task.andThen (\_ -> Connection.send 1000 [ 1 ] connection)
                |> Task.map (\_ -> "sent")

        "no byte" ->
            Connection.send 1000 [ 1, 256 ] connection |> Task.map (\_ -> "sent")

        "twice" ->
            answer "good" connection
                |> Task.andThen (\one -> answer "bytes" connection |> Task.map (\two -> one ++ ", " ++ two))

        _ ->
            answer text connection
                |> Task.andThen (\said -> Connection.close connection |> Task.map (\_ -> said))


{-| Sends the text and a line break, and a long answer is long both ways.
-}
answer : String -> Connection -> Task String String
answer text connection =
    let
        more =
            if text == "long" then
                List.repeat 200000 120

            else
                []
    in
    connection
        |> Connection.send 5000 (List.map Char.toCode (String.toList text) ++ more ++ [ 10 ])
        |> Task.andThen (\_ -> Connection.receiveUntil (limitOf text) whole connection)


limitOf : String -> Int
limitOf text =
    if List.member text [ "hang", "half", "crawl" ] then
        300

    else
        5000


{-| The length and the sum of a line, or `Nothing` as long as it has no end.
-}
whole : List Int -> Maybe (Result String String)
whole bytes =
    case List.reverse bytes of
        10 :: before ->
            if List.member 0 before then
                Just (Err "a zero in it")

            else
                Just (Ok (String.fromInt (List.length before) ++ " bytes, sum " ++ String.fromInt (List.sum before)))

        _ ->
            Nothing
