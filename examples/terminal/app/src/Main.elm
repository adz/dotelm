module Main exposing (main)

import Json.Decode as Decode exposing (Decoder)
import Task exposing (Task)
import Terminal


main : Terminal.Command
main =
    Terminal.command
        (Terminal.arguments
            |> Task.andThen
                (\args ->
                    case args of
                        [] ->
                            lines 0

                        [ "--whole" ] ->
                            Terminal.readAll |> Task.andThen render

                        _ ->
                            Terminal.writeError "usage: elm-diagnostics [--whole]\n"
                                |> Task.map (\_ -> 2)
                )
        )


lines : Int -> Task String Int
lines status =
    Terminal.readLine
        |> Task.andThen
            (\line ->
                case line of
                    Nothing ->
                        Task.succeed status

                    Just text ->
                        render text |> Task.andThen (\code -> lines (max status code))
            )


render : String -> Task String Int
render text =
    case Decode.decodeString diagnostics text of
        Ok messages ->
            Terminal.write (String.concat messages) |> Task.map (\_ -> 0)

        Err _ ->
            Terminal.writeError "invalid diagnostics JSON (expected version 1)\n"
                |> Task.map (\_ -> 1)


diagnostics : Decoder (List String)
diagnostics =
    Decode.field "version" Decode.int
        |> Decode.andThen
            (\version ->
                if version == 1 then
                    Decode.field "diagnostics" (Decode.list diagnostic)

                else
                    Decode.fail "expected version 1"
            )


diagnostic : Decoder String
diagnostic =
    Decode.map6
        (\path position code expected found hint ->
            path ++ position ++ ": " ++ code ++ ": expected " ++ expected ++ "; found " ++ found ++ ". " ++ hint ++ "\n"
        )
        (Decode.field "path" Decode.string)
        (Decode.at [ "range", "start" ]
            (Decode.map2 (\line column -> ":" ++ String.fromInt line ++ ":" ++ String.fromInt column)
                (Decode.field "line" Decode.int)
                (Decode.field "column" Decode.int)
            )
        )
        (Decode.field "code" Decode.string)
        (Decode.field "expected" Decode.string)
        (Decode.field "found" Decode.string)
        (Decode.field "hint" Decode.string)
