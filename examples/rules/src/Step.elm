module Step exposing (Id(..), Model, Msg(..), Request(..), step)


type Id
    = First
    | Second


type Msg
    = Close
    | Tick
    | Move
    | Add Id


type Request
    = NothingRequested
    | ClosedRequested
    | AddedRequested Id


type alias Model =
    { closed : Bool
    , count : Int
    , left : Int
    , right : Int
    , units : Int
    , cents : Int
    , selected : List Id
    , catalog : List Id
    }


step : Msg -> Model -> ( Model, Request )
step message model =
    case message of
        Close ->
            ( { model | closed = True }, ClosedRequested )

        Tick ->
            ( model |> countOne |> sellOne, NothingRequested )

        Move ->
            if model.left > 0 && model.right < 100 then
                ( { model | left = model.left - 1, right = model.right + 1 }, NothingRequested )

            else
                ( model, NothingRequested )

        Add id ->
            ( { model | selected = id :: model.selected, catalog = id :: model.catalog }, AddedRequested id )


countOne : Model -> Model
countOne model =
    if model.count < 100 then
        { model | count = model.count + 1 }

    else
        model


sellOne : Model -> Model
sellOne model =
    if model.units < 100 then
        { model | units = model.units + 1, cents = (model.units + 1) * 100 }

    else
        model
