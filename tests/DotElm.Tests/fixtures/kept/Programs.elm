module Programs exposing (..)

{-| A program gives `update` the model and the messages that its functions made. That they keep a rule is asked where
they are made, when the signature of the program names their types.
-}


type alias Line =
    invariant { count } -> count >= 1
    { name : String, count : Int }


type Msg
    = Tick


empty : { name : String, count : Int }
empty =
    { name = "", count = 0 }


start : () -> ( Line, Cmd Msg )
start _ =
    ( { name = "", count = 1 }, Cmd.none )


update : Msg -> Line -> ( Line, Cmd Msg )
update _ line =
    ( { line | name = "a" }, Cmd.none )


amount : Line -> Int
amount line =
    line.count


general : (() -> ( model, Cmd msg )) -> (msg -> model -> ( model, Cmd msg )) -> Program () model msg
general first next =
    Platform.worker { init = first, update = next, subscriptions = \_ -> Sub.none }


rightGeneral : Program () Line Msg
rightGeneral =
    general start update


rightDirect : Program () Line Msg
rightDirect =
    Platform.worker { init = start, update = update, subscriptions = \_ -> Sub.none }


type alias Setup model =
    { update : Msg -> model -> ( model, Cmd Msg ), first : model }


setUp : Setup model -> Program () model Msg
setUp parts =
    Platform.worker { init = \_ -> ( parts.first, Cmd.none ), update = parts.update, subscriptions = \_ -> Sub.none }


rightSetUp : Program () Line Msg
rightSetUp =
    setUp { first = { name = "", count = 1 }, update = update }


loose : (Msg -> { name : String, count : Int } -> ( Int, Cmd Msg )) -> Program () Int Msg
loose next =
    Platform.worker
        { init = \_ -> next Tick empty
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


total : Msg -> Line -> ( Int, Cmd Msg )
total _ line =
    ( line.count, Cmd.none )


wrongLoose : Program () Int Msg
wrongLoose =
    loose total


wrongFirst : Program () Line Msg
wrongFirst =
    setUp { first = empty, update = update }


wrongUnsignedModel =
    Platform.worker { init = \_ -> ( empty, Cmd.none ), update = update, subscriptions = \_ -> Sub.none }


wrongUnsignedSetUp =
    setUp { first = empty, update = update }


wrongUnsignedGeneral =
    general (\_ -> ( empty, Cmd.none )) update


type alias Plain =
    { name : String, count : Int }


type alias Weak =
    invariant { count } -> count >= 0
    { name : String, count : Int }


wrongPlainModel : Program () Plain Msg
wrongPlainModel =
    Platform.worker { init = \_ -> ( empty, Cmd.none ), update = update, subscriptions = \_ -> Sub.none }


wrongWeakModel : Program () Weak Msg
wrongWeakModel =
    Platform.worker { init = \_ -> ( empty, Cmd.none ), update = update, subscriptions = \_ -> Sub.none }


wrongPlainLambda : Program () Plain Msg
wrongPlainLambda =
    Platform.worker
        { init = \_ -> ( empty, Cmd.none )
        , update = \msg model -> update msg model
        , subscriptions = \_ -> Sub.none
        }


wrongView : Program () Plain Msg
wrongView =
    Platform.worker
        { init = \_ -> ( empty, Cmd.none )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \model -> watched model
        }


watched : Line -> Sub Msg
watched _ =
    Sub.none


rightLambda : Program () Line Msg
rightLambda =
    Platform.worker
        { init = \_ -> start ()
        , update = \msg model -> update msg model
        , subscriptions = \model -> watched model
        }


rightNear : Bool -> Program () Line Msg
rightNear isBig =
    let
        first =
            if isBig then
                9

            else
                1
    in
    if isBig then
        Platform.worker
            { init = \_ -> ( { name = "", count = first }, Cmd.none ), update = update, subscriptions = watched }

    else
        rightLambda


wrongLetProgram : Bool -> Program () Line Msg
wrongLetProgram isBig =
    let
        other =
            Platform.worker { init = \_ -> ( empty, Cmd.none ), update = update, subscriptions = \_ -> Sub.none }
    in
    if isBig then
        other

    else
        rightLambda


type News
    = Came Line
    | Went


hear : News -> Int -> ( Int, Cmd News )
hear news model =
    case news of
        Came line ->
            ( model + min 5 (amount line), Cmd.none )

        Went ->
            ( model, Cmd.none )


rightNews : Program () Int News
rightNews =
    Platform.worker { init = \_ -> ( 0, Cmd.none ), update = hear, subscriptions = \_ -> Sub.none }


wrongNews : Program () Int News
wrongNews =
    Platform.worker
        { init = \_ -> ( 0, Cmd.map (\_ -> Came empty) Cmd.none ), update = hear, subscriptions = \_ -> Sub.none }


wrongNewsUnsigned =
    Platform.worker
        { init = \_ -> ( 0, Cmd.map (\_ -> Came empty) Cmd.none ), update = hear, subscriptions = \_ -> Sub.none }
