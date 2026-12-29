module Starts exposing (main)

{-| Starts `helper.c` in every way, and says what came of it. .NET and C must say the same.
-}

import Bytes.Encode as Encode
import ChildProcess exposing (Channel(..), Command, Error(..))
import FileSystem
import Process
import Task exposing (Task)
import Terminal
import Time


{-| The path of the helper, and a folder to work in.
-}
main : Terminal.Command
main =
    Terminal.command
        (Terminal.arguments
            |> Task.andThen
                (\arguments ->
                    case arguments of
                        [ helper, folder ] ->
                            Task.sequence (List.map told (cases helper folder)) |> Task.map (\_ -> 0)

                        _ ->
                            Task.fail "the helper and a folder"
                )
        )


told : ( String, Task String String ) -> Task String ()
told ( name, work ) =
    work
        |> Task.onError (\why -> Task.succeed ("failed: " ++ why))
        |> Task.andThen (\said -> Terminal.writeLine (name ++ ": " ++ said))


cases : String -> String -> List ( String, Task String String )
cases helper folder =
    let
        start words =
            ChildProcess.commandArgs helper words

        flood count =
            start [ "flood", String.fromInt count ]
    in
    [ ( "words"
      , start [ "words", "a b", "", "\"", "\\", "a\\\"b", "c\\", "d e\\", "*", "$HOME", "%PATH%", "ü 😀", "x\ty", "-n" ]
            |> output
      )
    , ( "variables"
      , start [ "variables", "DOTELM_ONE", "DOTELM_TWO", "DOTELM_KEPT", "DOTELM_GONE" ]
            |> ChildProcess.environment "DOTELM_ONE" "first ü=2"
            |> ChildProcess.environment "DOTELM_ONE" "ü=1"
            |> ChildProcess.removeEnvironment "DOTELM_GONE"
            |> output
      )
    , ( "folder", start [ "folder" ] |> ChildProcess.workingDirectory folder |> output )
    , ( "no input", start [ "repeat" ] |> output )
    , ( "input", start [ "repeat" ] |> ChildProcess.stdinFromText "one\ntwo ü" |> output )
    , ( "large input"
      , start [ "repeat" ]
            |> ChildProcess.stdinFromBytes (Encode.encode (Encode.string (String.repeat 300000 "0123456789")))
            |> sizes
      )
    , ( "input that nobody reads"
      , start [ "exit", "0", "" ] |> ChildProcess.stdinFromText (String.repeat 100000 "0123456789") |> sizes
      )
    , ( "bytes", start [ "raw" ] |> run (\ended -> Debug.toString ( ended.stdout, ChildProcess.text ended.stdout )) )
    , ( "flood", flood 100000 |> sizes )
    , ( "all errors", flood 100000 |> ChildProcess.captureStderrAll |> sizes )
    , ( "tail", flood 100000 |> ChildProcess.captureTail 14 |> output )
    , ( "tail that fits", flood 1 |> ChildProcess.captureTail 12 |> run (.stdout >> Debug.toString) )
    , ( "nothing", flood 10 |> ChildProcess.captureNothing |> ChildProcess.captureStderrNothing |> sizes )
    , ( "most output", flood 100000 |> ChildProcess.maxOutputBytes (Just 1000) Nothing |> sizes )
    , ( "most errors", flood 100000 |> ChildProcess.maxOutputBytes Nothing (Just 1000) |> sizes )
    , ( "just the most", flood 10 |> ChildProcess.maxOutputBytes (Just 120) (Just 120) |> sizes )
    , ( "code", start [ "exit", "7", "it broke ü\n" ] |> output )
    , ( "code without words", start [ "exit", "255", "" ] |> output )
    , ( "allowed code", start [ "exit", "7", "fine" ] |> ChildProcess.successCodes [ 0, 7 ] |> code )
    , ( "code 0 is refused", start [ "exit", "0", "" ] |> ChildProcess.successCodes [ 1 ] |> code )
    , ( "ended by a signal", start [ "signal", "15" ] |> ChildProcess.successCodes [ 143 ] |> code )
    , ( "no program", ChildProcess.commandArgs "no-such-program-here" [] |> code )
    , ( "no path", ChildProcess.commandArgs "./no/such/program" [] |> code )
    , ( "no name", ChildProcess.commandArgs " " [] |> code )
    , ( "zero", start [ "words", "a\u{0000}b" ] |> code )
    , ( "bad variable", start [] |> ChildProcess.environment "A=B" "c" |> code )
    , ( "no folder", start [ "folder" ] |> ChildProcess.workingDirectory "no/such/folder" |> code )
    , ( "timeout", start [ "sleep", "5000" ] |> ChildProcess.timeout 200 |> code |> soon )
    , ( "overall timeout", start [ "sleep", "5000" ] |> ChildProcess.overallTimeout 200 |> code |> soon )
    , ( "the nearer one"
      , start [ "sleep", "5000" ] |> ChildProcess.timeout 3000 |> ChildProcess.overallTimeout 200 |> code |> soon
      )
    , ( "in time", start [ "sleep", "50" ] |> ChildProcess.timeout 4000 |> ChildProcess.overallTimeout 4000 |> code )
    , ( "one that is left has the output"
      , start [ "leave", "leave", "sleep", "600" ] |> ChildProcess.timeout 400 |> code |> after 500
      )
    , ( "one that is left has it too long"
      , start [ "leave", "leave", "sleep", "1500" ] |> ChildProcess.overallTimeout 300 |> code |> soon
      )
    , ( "all that it started stops"
      , start [ "with", "with", "later", "700", folder ++ "/left" ]
            |> ChildProcess.timeout 200
            |> code
            |> Task.onError Task.succeed
            |> Task.andThen
                (\said ->
                    Process.sleep 1000
                        |> Task.andThen (\_ -> FileSystem.exists (folder ++ "/left"))
                        |> Task.map (\isThere -> said ++ Debug.toString isThere)
                        |> Task.mapError FileSystem.describe
                )
      )
    , ( "twenty at once are twenty in a row"
      , List.range 1 20
            |> List.map (\number -> start [ "words", String.fromInt number ] |> output)
            |> Task.sequence
            |> Task.map String.concat
      )
    ]


run : (ChildProcess.Completion -> String) -> Command -> Task String String
run shown command =
    ChildProcess.run command
        |> Task.map shown
        |> Task.mapError (\error -> kind error ++ ChildProcess.describe error)


output : Command -> Task String String
output =
    run (\ended -> String.replace "\n" "|" (ChildProcess.text ended.stdout))


code : Command -> Task String String
code =
    run (\ended -> "code " ++ String.fromInt ended.exitCode)


sizes : Command -> Task String String
sizes =
    run (\ended -> Debug.toString ( ended.stdout, ended.stderr ))


{-| The case, since two could have the same words.
-}
kind : Error -> String
kind error =
    case error of
        StartFailed _ _ ->
            "StartFailed "

        TimedOut _ _ ->
            "TimedOut "

        OverallTimedOut _ _ ->
            "OverallTimedOut "

        OutputTooLarge _ Stdout _ ->
            "OutputTooLarge "

        OutputTooLarge _ Stderr _ ->
            "ErrorsTooLarge "

        ExitFailed _ _ ->
            "ExitFailed "

        IoFailed _ _ ->
            "IoFailed "


{-| Says so when something took much longer than its limit of 200 ms.
-}
soon : Task String String -> Task String String
soon =
    timed (\passed -> passed < 1400) "but late"


after : Int -> Task String String -> Task String String
after milliseconds =
    timed (\passed -> passed >= milliseconds) "but early"


timed : (Int -> Bool) -> String -> Task String String -> Task String String
timed isRight otherwise work =
    let
        ended started said =
            Time.now
                |> Task.map
                    (\now ->
                        if isRight (Time.posixToMillis now - Time.posixToMillis started) then
                            said

                        else
                            said ++ " " ++ otherwise
                    )
    in
    Time.now
        |> Task.andThen (\started -> work |> Task.onError Task.succeed |> Task.andThen (ended started))
