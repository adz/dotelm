module Main exposing (main)

{-| Does what the lines of its input say, in the folder it is given. It is run on .NET and as C, and both must do the
same. What waits between two steps holds a value of every kind, since C has to copy all of them.
-}

import Array exposing (Array)
import Binary
import Bytes exposing (Bytes)
import Bytes.Encode as Encode
import Dict exposing (Dict)
import FileSystem exposing (Error(..))
import Files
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
    , block : Maybe Bytes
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
    , block = Nothing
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
                        Files.exclusively kindOf (folder ++ "/owner.lock") 0 <|
                            do
                                Terminal.writeLine "holding"
                                _ <- Terminal.readLine
                                Task.succeed 0

                    Just words ->
                        done folder words
                            |> Task.onError (\why -> Task.succeed ("failed " ++ why))
                            |> Task.andThen (\said -> Terminal.writeLine said |> Task.map (\_ -> said))
                            |> Task.andThen (\said -> follow folder (next (String.join " " words) said model))
            )


{-| The kind of a failure, and our own words. Those of the system are not the same on .NET.
-}
kindOf : FileSystem.Error -> String
kindOf error =
    case error of
        FileNotFound _ ->
            "FileNotFound"

        DirectoryNotFound _ ->
            "DirectoryNotFound"

        Unauthorized _ _ ->
            "Unauthorized"

        InvalidPath _ reason ->
            "InvalidPath " ++ reason

        PathTooLong _ _ ->
            "PathTooLong"

        Busy _ ->
            "Busy"

        Io _ reason ->
            if List.any (\ours -> String.contains ours reason) [ "line break", "UTF-8", "half" ] then
                "Io " ++ reason

            else
                "Io"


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
        , block = Just (Binary.kept said)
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
    , Debug.toString ( model.block, Maybe.map Bytes.width model.block )
    , Maybe.map Binary.textIn model.block |> Maybe.withDefault ""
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

        file work =
            Task.mapError kindOf work
    in
    case words of
        "append" :: name :: rest ->
            Files.appendLine (path name) (String.join " " rest) |> Task.map (\_ -> "added") |> file

        -- A line of input has no line break, so the text says where one goes.
        "write" :: name :: rest ->
            Files.writeAllTextAtomic (path name) (String.join " " rest |> String.replace ";" "\n")
                |> Task.map (\_ -> "written")
                |> file

        [ "broken", name ] ->
            Files.appendLine (path name) "two\nlines" |> Task.map (\_ -> "added") |> file

        [ "half", name ] ->
            Files.writeAllTextAtomic (path name) (String.left 1 "😀") |> Task.map (\_ -> "written") |> file

        [ "lines", name ] ->
            Files.readLines (path name)
                |> Task.map (\lines -> String.fromInt (List.length lines) ++ ":" ++ String.join "|" lines)
                |> file

        [ "read", name ] ->
            FileSystem.readAllText (path name) |> file

        [ "delete", name ] ->
            FileSystem.deleteFile (path name) |> Task.map (\_ -> "deleted") |> file

        [ "names", name ] ->
            FileSystem.names (path name) |> Task.map (String.join "|") |> file

        [ "find", start, name, expected ] ->
            Files.findAbove name (path start)
                |> Task.map
                    (\found ->
                        if found == Just (path expected) then
                            "found"

                        else
                            "wrong folder"
                    )
                |> file

        [ "above", start, name ] ->
            Files.findAbove name start |> Task.map (Maybe.withDefault "nowhere") |> file

        [ "where", start ] ->
            Task.map2 (\whole parent -> whole ++ " in " ++ Maybe.withDefault "nothing" parent)
                (FileSystem.getFullPath start)
                (FileSystem.getParent start)
                |> file

        [ "exists", name ] ->
            FileSystem.exists (path name)
                |> Task.map
                    (\found ->
                        if found then
                            "there"

                        else
                            "not there"
                    )
                |> file

        [ "save", name, count ] ->
            let
                every =
                    List.range 1 (String.toInt count |> Maybe.withDefault 0)
                        |> List.map (\number -> Encode.unsignedInt8 (modBy 256 (number * 7)))
            in
            FileSystem.writeAllBytes (path name) (Encode.encode (Encode.sequence every))
                |> Task.map (\_ -> "saved")
                |> file

        [ "copy", name, other ] ->
            FileSystem.readAllBytes (path name)
                |> Task.andThen (\found -> FileSystem.writeAllBytes (path other) found)
                |> Task.map (\_ -> "copied")
                |> file

        [ "length", name ] ->
            FileSystem.getFileLength (path name) |> Task.map String.fromInt |> file

        [ "age", name ] ->
            Task.map2 (\written now -> abs (Time.posixToMillis now - Time.posixToMillis written) < 60000)
                (FileSystem.getFileLastWriteTimeUtc (path name))
                Time.now
                |> Task.map
                    (\isNew ->
                        if isNew then
                            "new"

                        else
                            "old"
                    )
                |> file

        [ "folder", name ] ->
            FileSystem.createDirectory (path name) |> Task.map (\_ -> "made") |> file

        [ "move", name, other ] ->
            FileSystem.moveFile (path name) (path other) False |> Task.map (\_ -> "moved") |> file

        [ "replace", name, other ] ->
            FileSystem.moveFile (path name) (path other) True |> Task.map (\_ -> "moved") |> file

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

        [ "bytes" ] ->
            Bytes.getHostEndianness
                |> Task.map (\order -> String.join "\n" (Debug.toString order :: Binary.said 7))

        [ "lock" ] ->
            Files.exclusively kindOf (path "owner.lock") 20 (Task.succeed "acquired")

        [ "lock-failure" ] ->
            Files.exclusively kindOf (path "owner.lock") 20 (Task.fail "body failed")
                |> Task.onError (\problem -> Files.exclusively kindOf (path "owner.lock") 0 (Task.succeed problem))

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
