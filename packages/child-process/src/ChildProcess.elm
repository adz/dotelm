module ChildProcess exposing
    ( Command, commandArgs, workingDirectory, environment, removeEnvironment, stdinFromText, stdinFromBytes
    , captureAll, captureTail, captureNothing, captureStderrAll, captureStderrTail, captureStderrNothing
    , timeout, overallTimeout, maxOutputBytes, successCodes
    , run, Completion, Capture, text
    , Error(..), Channel(..), describe
    )

{-| Other programs: start one, give it input, and collect what it says.

    commit : Task ChildProcess.Error String
    commit =
        ChildProcess.commandArgs "git" [ "rev-parse", "HEAD" ]
            |> ChildProcess.timeout 5000
            |> ChildProcess.run
            |> Task.map (.stdout >> ChildProcess.text >> String.trim)

There is never a shell in between, so an argument may hold any character and means only itself.

@docs Command, commandArgs, workingDirectory, environment, removeEnvironment, stdinFromText, stdinFromBytes


# What is kept of the output

@docs captureAll, captureTail, captureNothing, captureStderrAll, captureStderrTail, captureStderrNothing


# Limits

@docs timeout, overallTimeout, maxOutputBytes, successCodes


# Running

@docs run, Completion, Capture, text


# Failures

@docs Error, Channel, describe

-}

import Bytes exposing (Bytes)
import Bytes.Encode
import ChildProcess.Raw as Raw
import Dict exposing (Dict)
import Task exposing (Task)


{-| A program with its arguments and everything that is said about how to run it.
-}
type Command
    = Command
        { program : String
        , arguments : List String
        , folder : Maybe String
        , environment : Dict String (Maybe String)
        , input : Bytes
        , timeout : Maybe Int
        , overallTimeout : Maybe Int
        , keptOutput : Maybe Int
        , keptErrors : Maybe Int
        , mostOutput : Maybe Int
        , mostErrors : Maybe Int
        , successCodes : List Int
        }


{-| A program and its arguments. A name alone is looked up in the folders of `PATH`, and never in the working folder. A
name with a slash is a path from the working folder of the program that calls this.

On Windows the ending of the name may be left out. A `.cmd` or `.bat` file is refused, since those cannot be given every
argument safely: name the program that it starts.

-}
commandArgs : String -> List String -> Command
commandArgs program arguments =
    Command
        { program = program
        , arguments = arguments
        , folder = Nothing
        , environment = Dict.empty
        , input = Bytes.Encode.encode (Bytes.Encode.sequence [])
        , timeout = Nothing
        , overallTimeout = Nothing
        , keptOutput = Nothing
        , keptErrors = Just 65536
        , mostOutput = Nothing
        , mostErrors = Nothing
        , successCodes = [ 0 ]
        }


{-| The folder that the program works in. Without it that is the folder of the program that calls this.
-}
workingDirectory : String -> Command -> Command
workingDirectory folder (Command command) =
    Command { command | folder = Just folder }


{-| Sets a variable for the program. It has all others that the caller has.
-}
environment : String -> String -> Command -> Command
environment name value (Command command) =
    Command { command | environment = Dict.insert name (Just value) command.environment }


{-| Takes a variable away that the caller has.
-}
removeEnvironment : String -> Command -> Command
removeEnvironment name (Command command) =
    Command { command | environment = Dict.insert name Nothing command.environment }


{-| What the program reads, as UTF-8. Without this it finds the end at once.
-}
stdinFromText : String -> Command -> Command
stdinFromText input =
    stdinFromBytes (Bytes.Encode.encode (Bytes.Encode.string input))


{-| What the program reads. It may end without reading all of it.
-}
stdinFromBytes : Bytes -> Command -> Command
stdinFromBytes input (Command command) =
    Command { command | input = input }


{-| Keeps all of the output, as happens when nothing else is said.
-}
captureAll : Command -> Command
captureAll (Command command) =
    Command { command | keptOutput = Nothing }


{-| Keeps the last bytes of the output, this many at most.
-}
captureTail : Int -> Command -> Command
captureTail most (Command command) =
    Command { command | keptOutput = Just (max 0 most) }


{-| Reads the output and keeps nothing.
-}
captureNothing : Command -> Command
captureNothing =
    captureTail 0


{-| Keeps all that the program writes as errors. When nothing is said, that is the last 65,536 bytes.
-}
captureStderrAll : Command -> Command
captureStderrAll (Command command) =
    Command { command | keptErrors = Nothing }


{-| Keeps the last bytes of the errors, this many at most.
-}
captureStderrTail : Int -> Command -> Command
captureStderrTail most (Command command) =
    Command { command | keptErrors = Just (max 0 most) }


{-| Reads the errors and keeps nothing.
-}
captureStderrNothing : Command -> Command
captureStderrNothing =
    captureStderrTail 0


{-| How many milliseconds the program may take until it ends. Then it is stopped, with all that it started. When nothing
is said there is no limit.
-}
timeout : Int -> Command -> Command
timeout milliseconds (Command command) =
    Command { command | timeout = Just (max 1 milliseconds) }


{-| How many milliseconds everything may take. That is longer than the program itself when something that it started
still holds its output open.
-}
overallTimeout : Int -> Command -> Command
overallTimeout milliseconds (Command command) =
    Command { command | overallTimeout = Just (max 1 milliseconds) }


{-| How many bytes may come at most of the output and of the errors. One more, and the program is stopped. This is no
limit to what is kept.
-}
maxOutputBytes : Maybe Int -> Maybe Int -> Command -> Command
maxOutputBytes output errors (Command command) =
    Command { command | mostOutput = Maybe.map (max 0) output, mostErrors = Maybe.map (max 0) errors }


{-| The exit codes that are no failure. When nothing is said, that is 0 alone.
-}
successCodes : List Int -> Command -> Command
successCodes codes (Command command) =
    Command { command | successCodes = codes }


{-| How a program ended, and what it said. On Linux a program that a signal ended has 128 and the number of that signal.
-}
type alias Completion =
    { exitCode : Int
    , stdout : Capture
    , stderr : Capture
    }


{-| What is kept, and whether something before it was left out.
-}
type alias Capture =
    { bytes : Bytes
    , truncated : Bool
    }


{-| What was kept, as a text. What is no UTF-8 becomes `�`.
-}
text : Capture -> String
text capture =
    Raw.textOf capture.bytes


{-| Why there is no result. Each case begins with the name of the program.

  - `StartFailed`: it could not be started, with the reason.
  - `TimedOut` and `OverallTimedOut`: it was stopped after this many milliseconds.
  - `OutputTooLarge`: it was stopped because it wrote more than this many bytes.
  - `ExitFailed`: it ended with a code that is no success.
  - `IoFailed`: its input or output broke, with the reason.

-}
type Error
    = StartFailed String String
    | TimedOut String Int
    | OverallTimedOut String Int
    | OutputTooLarge String Channel Int
    | ExitFailed String Completion
    | IoFailed String String


{-| The two ways that a program writes.
-}
type Channel
    = Stdout
    | Stderr


{-| Runs the program until it has ended and all of its output is there.
-}
run : Command -> Task Error Completion
run (Command command) =
    needs ChildProcess
    case unusable command of
        Just reason ->
            Task.fail (StartFailed command.program reason)

        Nothing ->
            Raw.run
                (command.program :: command.arguments)
                command.folder
                (Dict.foldr (\name value -> (::) (variable name value)) [] command.environment)
                command.input
                ([ command.timeout
                 , command.overallTimeout
                 , command.keptOutput
                 , command.keptErrors
                 , command.mostOutput
                 , command.mostErrors
                 ]
                    |> List.map (Maybe.withDefault -1)
                )
                |> Task.mapError
                    (\( kind, reason ) ->
                        case kind of
                            "TimedOut" ->
                                TimedOut command.program (Maybe.withDefault 0 command.timeout)

                            "OverallTimedOut" ->
                                OverallTimedOut command.program (Maybe.withDefault 0 command.overallTimeout)

                            "OutputTooLarge" ->
                                if reason == "stdout" then
                                    OutputTooLarge command.program Stdout (Maybe.withDefault 0 command.mostOutput)

                                else
                                    OutputTooLarge command.program Stderr (Maybe.withDefault 0 command.mostErrors)

                            "StartFailed" ->
                                StartFailed command.program reason

                            _ ->
                                IoFailed command.program reason
                    )
                |> Task.andThen
                    (\( exitCode, ( output, outputIsCut ), ( errors, errorsAreCut ) ) ->
                        let
                            completion =
                                { exitCode = exitCode
                                , stdout = { bytes = output, truncated = outputIsCut }
                                , stderr = { bytes = errors, truncated = errorsAreCut }
                                }
                        in
                        if List.member exitCode command.successCodes then
                            Task.succeed completion

                        else
                            Task.fail (ExitFailed command.program completion)
                    )


variable : String -> Maybe String -> String
variable name value =
    case value of
        Just set ->
            name ++ "=" ++ set

        Nothing ->
            name


{-| What no system can pass on, and would cut or refuse in its own way.
-}
unusable :
    { command
        | program : String
        , arguments : List String
        , folder : Maybe String
        , environment : Dict String (Maybe String)
    }
    -> Maybe String
unusable command =
    let
        hasZero =
            String.contains "\u{0000}"

        names =
            Dict.keys command.environment
    in
    if String.trim command.program == "" then
        Just "the program has no name"

    else if
        List.any hasZero (command.program :: command.arguments)
            || List.any hasZero (names ++ List.filterMap identity (Dict.values command.environment))
            || (Maybe.map hasZero command.folder |> Maybe.withDefault False)
    then
        Just "a text with a zero character cannot be given to a program"

    else if List.any (\name -> name == "" || String.contains "=" name) names then
        Just "the name of a variable cannot be empty or have = in it"

    else
        Nothing


{-| A failure in words. For `ExitFailed` those are the code and what the program wrote as errors.
-}
describe : Error -> String
describe error =
    case error of
        StartFailed program reason ->
            program ++ " could not be started: " ++ reason

        TimedOut program milliseconds ->
            program ++ " did not end within " ++ String.fromInt milliseconds ++ " ms and was stopped"

        OverallTimedOut program milliseconds ->
            program ++ " and its output did not end within " ++ String.fromInt milliseconds ++ " ms"

        OutputTooLarge program channel most ->
            program ++ " wrote more than " ++ String.fromInt most ++ " bytes " ++ named channel ++ " and was stopped"

        ExitFailed program completion ->
            case String.trim (text completion.stderr) of
                "" ->
                    program ++ " ended with exit code " ++ String.fromInt completion.exitCode

                said ->
                    program ++ " ended with exit code " ++ String.fromInt completion.exitCode ++ ": " ++ said

        IoFailed program reason ->
            "the input or output of " ++ program ++ " broke: " ++ reason


named : Channel -> String
named channel =
    case channel of
        Stdout ->
            "of output"

        Stderr ->
            "of errors"
