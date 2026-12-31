module Main exposing (main)

import Bitwise
import Process
import Task exposing (Task)
import Web
import Web.Path as Path


main : Task String ()
main =
    Web.serve "127.0.0.1"
        LISTEN_PORT
        [ Web.get (Path.s "quick") (\_ -> Web.text "ok" |> Task.succeed)
        , Web.get (Path.s "wait") (\_ -> Process.sleep 60000 |> Task.map (\_ -> Web.text "waited"))
        , Web.get (numbered "slow") (\_ steps -> calculate steps 1 |> answer)
        , Web.get (numbered "fault") (\_ number -> answer (9223372036854775807 + number))
        , Web.get (numbered "recursion") (\_ number -> deeper number |> answer)
        ]


numbered name =
    Path.s name |> Path.slash Path.int


answer number =
    number |> String.fromInt |> Web.text |> Task.succeed


calculate left value =
    if left <= 0 then
        value

    else
        calculate (left - 1) (Bitwise.and 0x7FFFFFFF (value * 1103515 + 12345))


deeper number =
    if number < 0 then
        0

    else
        1 + deeper (number + 1)
