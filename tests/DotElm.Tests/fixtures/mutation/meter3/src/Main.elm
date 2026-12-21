module Main exposing (main)

import Http
import Meter exposing (Meter)


type Model
    = Loading
    | Ready Meter
    | Stopped String


type Msg
    = GotSettings (Result Http.Error Meter.Settings)


main : Program () Model Msg
main =
    Platform.worker
        { init = \() -> ( Loading, loadSettings )
        , update = update
        , subscriptions = \_ -> Sub.none
        }


loadSettings : Cmd Msg
loadSettings =
    Http.get
        { url = "https://config.example.com/meters/7.json"
        , expect = Http.expectJson GotSettings Meter.settingsDecoder
        }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg _ =
    case msg of
        GotSettings (Ok settings) ->
            case Meter.new settings of
                Just meter ->
                    ( Ready meter, Cmd.none )

                Nothing ->
                    ( Stopped "settings out of range", Cmd.none )

        GotSettings (Err _) ->
            ( Stopped "settings could not be loaded", Cmd.none )
