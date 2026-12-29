module Main exposing (main)

{-| Does what the lines of its input say, in the folder it is given. It is run on .NET and as C, and both must do the
same. What waits between two steps holds a value of every kind, since C has to copy all of them.
-}

import Array exposing (Array)
import Dict exposing (Dict)
import FileSystem
import Process
import Task exposing (Task)
import Terminal
import Time


type Held
    = Nobody
    | Someone { name : String, scores : List Int } (String -> String)
    | Both Held Held


type alias Model =
    { count : Int
    , ratio : Float
    , held : Held
    , rows : Array String
    , found : Dict String (List String)
    , change : Int -> Int
    , pair : ( Char, Bool )
    , shared : List (List Int)
    , empty : {}
    }


first : Model
first =
    { count = 0
    , ratio = 0.5
    , held = Nobody
    , rows = Array.fromList (List.repeat 40 "row")
    , found = Dict.empty
    , change = \number -> number + 1
    , pair = ( 'ü', True )
    , shared = []
    , empty = {}
    }


main : Terminal.Command
main =
    Terminal.command
        (Terminal.arguments
            |> Task.andThen
                (\arguments ->
                    case arguments of
                        folder :: rest ->
                            Terminal.writeLine (String.join "|" rest)
                                |> Task.andThen (\_ -> follow folder first)

                        [] ->
                            Task.fail "no folder ü"
                )
        )


follow : String -> Model -> Task String Int
follow folder model =
    Terminal.readLine
        |> Task.andThen
            (\line ->
                case Maybe.map (String.split " ") line of
                    Nothing ->
                        Terminal.write (shown model) |> Task.map (\_ -> model.count)

                    Just [ "stop", code ] ->
                        Task.succeed (String.toInt code |> Maybe.withDefault 9)

                    Just [ "fail", why ] ->
                        Task.fail why

                    Just [ "rest" ] ->
                        Terminal.readAll |> Task.andThen Terminal.write |> Task.map (\_ -> 0)

                    Just [ "hold" ] ->
                        FileSystem.exclusively (folder ++ "/owner.lock") 0 <|
                            do
                                Terminal.writeLine "holding"
                                _ <- Terminal.readLine
                                Task.succeed 0

                    Just words ->
                        done folder words
                            |> Task.onError (\why -> Task.succeed ("failed " ++ kindOf why))
                            |> Task.andThen (\said -> Terminal.writeLine said |> Task.map (\_ -> said))
                            |> Task.andThen (\said -> follow folder (next (String.join " " words) said model))
            )


{-| The system's own words for a fault are not the same on .NET.
-}
kindOf : String -> String
kindOf why =
    if String.contains "line break" why || String.contains "UTF-8" why || String.contains "half" why then
        String.split ": " why |> List.reverse |> List.head |> Maybe.withDefault why

    else
        String.split " " why |> List.head |> Maybe.withDefault why


next : String -> String -> Model -> Model
next line said model =
    { model
        | count = model.change model.count
        , ratio = model.ratio * 1.5
        , held = Both (Someone { name = line, scores = [ model.count, 7 ] } ((++) said)) (shallow model.held)
        , rows = Array.set 33 line model.rows |> Array.push said
        , found = Dict.update line (Maybe.withDefault [] >> (::) said >> Just) model.found
        , change =
            if modBy 5 model.count == 0 then
                \number -> number + String.length line

            else
                model.change
        , pair = ( Tuple.first model.pair, not (Tuple.second model.pair) )
        , shared = List.take 6 ((model.count :: List.concat (List.take 1 model.shared)) :: model.shared)
    }


{-| Keeps what a program holds from growing without end.
-}
shallow : Held -> Held
shallow held =
    case held of
        Both newest _ ->
            newest

        _ ->
            held


shown : Model -> String
shown model =
    [ String.fromInt model.count
    , String.fromInt (round (logBase 1.5 model.ratio))
    , shownHeld model.held
    , Array.toList model.rows |> List.drop 30 |> String.join ","
    , Dict.toList model.found |> List.map (\( key, said ) -> key ++ "=" ++ String.join "&" said) |> String.join ","
    , String.fromChar (Tuple.first model.pair)
    , List.map (List.map String.fromInt >> String.join " ") model.shared |> String.join "/"
    ]
        |> String.join "\n"


shownHeld : Held -> String
shownHeld held =
    case held of
        Nobody ->
            "nobody"

        Someone { name, scores } change ->
            change name ++ String.fromInt (List.sum scores)

        Both one other ->
            shownHeld one ++ " and " ++ shownHeld other


done : String -> List String -> Task String String
done folder words =
    let
        path name =
            folder ++ "/" ++ name
    in
    case words of
        "append" :: name :: rest ->
            FileSystem.appendLine (path name) (String.join " " rest) |> Task.map (\_ -> "added")

        -- A line of input has no line break, so the text says where one goes.
        "write" :: name :: rest ->
            FileSystem.write (path name) (String.join " " rest |> String.replace ";" "\n")
                |> Task.map (\_ -> "written")

        [ "broken", name ] ->
            FileSystem.appendLine (path name) "two\nlines" |> Task.map (\_ -> "added")

        [ "half", name ] ->
            FileSystem.write (path name) (String.left 1 "😀") |> Task.map (\_ -> "written")

        [ "lines", name ] ->
            FileSystem.readLines (path name)
                |> Task.map (\lines -> String.fromInt (List.length lines) ++ ":" ++ String.join "|" lines)

        [ "read", name ] ->
            FileSystem.read (path name) |> Task.map (Maybe.withDefault "none")

        [ "delete", name ] ->
            FileSystem.delete (path name) |> Task.map (\_ -> "deleted")

        [ "names", name ] ->
            FileSystem.names (path name) |> Task.map (String.join "|")

        [ "find", start, name, expected ] ->
            FileSystem.findAbove (path start) name
                |> Task.map
                    (\found ->
                        if found == Just (path expected) then
                            "found"

                        else
                            "wrong folder"
                    )

        [ "clock" ] ->
            do
                started <- milliseconds
                zone <- Time.here
                Process.sleep 20
                finished <- milliseconds
                let
                    waited =
                        if finished - started >= 10 then
                            "waited"

                        else
                            "did not wait"
                Task.succeed $"{Time.toHour zone (Time.millisToPosix 0)} {waited}"

        [ "lock" ] ->
            FileSystem.exclusively (path "owner.lock") 20 (Task.succeed "acquired")

        [ "lock-failure" ] ->
            FileSystem.exclusively (path "owner.lock") 20 (Task.fail "body failed")
                |> Task.onError (\problem -> FileSystem.exclusively (path "owner.lock") 0 (Task.succeed problem))

        [ "together", one, other ] ->
            Task.map2 (\left right -> left ++ right)
                (done folder [ "lines", one ])
                (Task.sequence [ done folder [ "read", other ], Task.succeed "end" ] |> Task.map (String.join "+"))

        [ "count", number ] ->
            countTo (String.toInt number |> Maybe.withDefault 0) 0 |> Task.map String.fromInt

        _ ->
            Task.succeed (String.reverse (String.join " " words))


milliseconds : Task String Int
milliseconds =
    Task.map Time.posixToMillis Time.now


countTo : Int -> Int -> Task String Int
countTo end number =
    if number >= end then
        Task.succeed number

    else
        Task.succeed (number + 1) |> Task.andThen (countTo end)
