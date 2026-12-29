module Main exposing (main)

import Json.Decode as Decode exposing (Decoder)
import Task exposing (Task)
import Terminal


main : Terminal.Command
main =
    needs Terminal
    Terminal.command (Terminal.arguments |> Task.andThen run)


run : List String -> Task String Int
run arguments =
    case arguments of
        [] ->
            lines 0

        [ "--whole" ] ->
            Terminal.readAll |> Task.andThen render

        _ ->
            do
                Terminal.writeError "usage: elm-diagnostics [--whole]\n"
                Task.succeed 2


{-| Answers each line, and gives the highest status of all.
-}
lines : Int -> Task String Int
lines status =
    do
        line <- Terminal.readLine
        case line of
            Nothing ->
                Task.succeed status

            Just text ->
                do
                    code <- render text
                    lines (max status code)


render : String -> Task String Int
render text =
    case Decode.decodeString diagnostics text of
        Ok messages ->
            do
                Terminal.write (String.concat messages)
                Task.succeed 0

        Err _ ->
            do
                Terminal.writeError "invalid diagnostics JSON (expected version 1)\n"
                Task.succeed 1


diagnostics : Decoder (List String)
diagnostics =
    do
        version <- Decode.field "version" Decode.int
        if version == 1 then
            Decode.field "diagnostics" (Decode.list diagnostic)

        else
            Decode.fail "expected version 1"


diagnostic : Decoder String
diagnostic =
    Decode.map6
        (\path position code expected found hint ->
            $"{path}{position}: {code}: expected {expected}; found {found}. {hint}\n"
        )
        (Decode.field "path" Decode.string)
        (Decode.at [ "range", "start" ]
            (Decode.map2 (\line column -> $":{line}:{column}")
                (Decode.field "line" Decode.int)
                (Decode.field "column" Decode.int)
            )
        )
        (Decode.field "code" Decode.string)
        (Decode.field "expected" Decode.string)
        (Decode.field "found" Decode.string)
        (Decode.field "hint" Decode.string)
