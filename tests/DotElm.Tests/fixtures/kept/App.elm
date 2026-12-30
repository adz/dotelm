module App exposing (..)

import Json
import Json.Decode as Decode exposing (Decoder)
import Task exposing (Task)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Model =
    invariant { total } -> total >= 0
    { lines : List Line, chosen : Maybe Line, total : Int }


type Msg
    = Added Line
    | Loaded (Result String Line)
    | Cleared


init : () -> ( Model, Cmd Msg )
init _ =
    ( { lines = [], chosen = Nothing, total = 0 }, Cmd.none )


rightLoad : Task String Line -> Cmd Msg
rightLoad task =
    Task.attempt Loaded task


loadLine : Task String Line
loadLine =
    Task.succeed { name = "a", count = 1 }


rightAttempt : Cmd Msg
rightAttempt =
    Task.attempt Loaded loadLine


rightPipe : Cmd Msg
rightPipe =
    loadLine |> Task.map Added |> Task.onError (\_ -> Task.succeed Cleared) |> Task.perform identity


rightInUpdate : Msg -> Model -> ( Model, Cmd Msg )
rightInUpdate msg model =
    case msg of
        Cleared ->
            ( model, Cmd.batch [ Task.attempt Loaded loadLine, Cmd.none ] )

        _ ->
            ( model, Cmd.none )


rightHelper : Decoder Line -> Decoder (List Line)
rightHelper one =
    Decode.oneOf [ Decode.list one, Decode.map List.singleton one ]


rightCount : Decoder Line -> Int
rightCount _ =
    1


wrongAttempt : Cmd Msg
wrongAttempt =
    Task.attempt Loaded (Task.succeed { name = "", count = 0 })


wrongCmd : Cmd Msg
wrongCmd =
    Task.perform (\_ -> Added { name = "", count = 0 }) (Task.succeed ())


wrongUse : Decoder (List Line)
wrongUse =
    rightHelper (Decode.succeed { name = "", count = 0 })


wrongCount : Int
wrongCount =
    rightCount (Decode.succeed { name = "", count = 0 })
