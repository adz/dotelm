module Flags exposing (..)

{-| What a program is given when it starts comes from outside. No proof sees it, so nothing may count on its rules.
-}

import Json
import Json.Decode as Decode exposing (Decoder)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Plain =
    { name : String, count : Int }


type Msg
    = Tick


type Told
    = Got Line


type Held
    = Held Line
    | Empty


init : Line -> ( Int, Cmd Msg )
init line =
    ( line.count, Cmd.none )


both : Int -> Line -> ( Int, Cmd Msg )
both extra line =
    ( line.count + extra, Cmd.none )


heldInit : Held -> ( Int, Cmd Msg )
heldInit held =
    case held of
        Held line ->
            init line

        Empty ->
            ( 0, Cmd.none )


listInit : List Line -> ( Int, Cmd Msg )
listInit lines =
    ( List.length lines, Cmd.none )


keep : Line -> ( Line, Cmd Msg )
keep line =
    ( line, Cmd.none )


update : Msg -> Int -> ( Int, Cmd Msg )
update _ model =
    ( model, Cmd.none )


updateLine : Msg -> Line -> ( Line, Cmd Msg )
updateLine _ model =
    ( model, Cmd.none )


none : model -> Sub Msg
none _ =
    Sub.none


tested : Plain -> ( Int, Cmd Msg )
tested given =
    if given.count >= 1 then
        init given

    else
        ( 0, Cmd.none )


read : Decode.Value -> ( Maybe Line, Cmd Msg )
read value =
    ( Decode.decodeValue lineFromJson value |> Result.toMaybe, Cmd.none )


updateRead : Msg -> Maybe Line -> ( Maybe Line, Cmd Msg )
updateRead _ model =
    ( model, Cmd.none )


plainTested : Program Plain Int Msg
plainTested =
    Platform.worker { init = tested, update = update, subscriptions = none }


rightRead : Program Decode.Value (Maybe Line) Msg
rightRead =
    Platform.worker { init = read, update = updateRead, subscriptions = none }


rightModel : Program () Line Msg
rightModel =
    Platform.worker { init = \_ -> keep { name = "", count = 1 }, update = updateLine, subscriptions = none }


plainInPlace : Program Plain Int Msg
plainInPlace =
    Platform.worker { init = \given -> ( given.count, Cmd.none ), update = update, subscriptions = none }


rightBefore : Program Plain Line Msg
rightBefore =
    Platform.worker
        { init = \given -> keep { given | count = max 1 given.count }, update = updateLine, subscriptions = none }


start : (flags -> ( Int, Cmd Msg )) -> Program flags Int Msg
start first =
    Platform.worker { init = first, update = update, subscriptions = none }


plainStart : Program Plain Int Msg
plainStart =
    start tested


wrongStart : Program Plain Int Msg
wrongStart =
    start init


wrongPlain : Program Plain Int Msg
wrongPlain =
    Platform.worker { init = init, update = update, subscriptions = none }


wrongNamed : Program Line Int Msg
wrongNamed =
    Platform.worker { init = init, update = update, subscriptions = none }


wrongNamedInPlace : Program Line Int Msg
wrongNamedInPlace =
    Platform.worker { init = \given -> ( given.count, Cmd.none ), update = update, subscriptions = none }


wrongNamedKeep : Program Line Line Msg
wrongNamedKeep =
    Platform.worker { init = keep, update = updateLine, subscriptions = none }


wrongNamedKeepInPlace : Program Line Line Msg
wrongNamedKeepInPlace =
    Platform.worker { init = \given -> ( given, Cmd.none ), update = updateLine, subscriptions = none }


wrongKeep : Program Plain Line Msg
wrongKeep =
    Platform.worker { init = keep, update = updateLine, subscriptions = none }


wrongLambda : Program Plain Int Msg
wrongLambda =
    Platform.worker { init = \given -> init given, update = update, subscriptions = none }


wrongPartial : Program Plain Int Msg
wrongPartial =
    Platform.worker { init = both 1, update = update, subscriptions = none }


wrongPart : Program { line : Plain } Int Msg
wrongPart =
    Platform.worker { init = \given -> init given.line, update = update, subscriptions = none }


wrongPattern : Program { line : Plain } Int Msg
wrongPattern =
    Platform.worker { init = \{ line } -> init line, update = update, subscriptions = none }


wrongComposed : Program { line : Plain } Int Msg
wrongComposed =
    Platform.worker { init = .line >> init, update = update, subscriptions = none }


wrongList : Program (List Plain) Int Msg
wrongList =
    Platform.worker { init = listInit, update = update, subscriptions = none }


wrongHeld : Program Held Int Msg
wrongHeld =
    Platform.worker { init = heldInit, update = update, subscriptions = none }


wrongLet : Program Plain Int Msg
wrongLet =
    let
        first given =
            init given
    in
    Platform.worker { init = first, update = update, subscriptions = none }


wrongRecord : Program Plain Int Msg
wrongRecord =
    let
        parts =
            { init = init, update = update, subscriptions = none }
    in
    Platform.worker parts


wrongPiped : Program Plain Int Msg
wrongPiped =
    { init = init, update = update, subscriptions = none } |> Platform.worker


wrongMessage : Program Plain Int Told
wrongMessage =
    Platform.worker
        { init = \given -> ( 0, Cmd.map (\_ -> Got given) Cmd.none )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


wrongUnsigned =
    Platform.worker { init = init, update = update, subscriptions = none }


type alias Parts flags =
    { first : flags -> ( Int, Cmd Msg ), other : Int }


assembled : Parts flags -> Program flags Int Msg
assembled parts =
    Platform.worker { init = parts.first, update = update, subscriptions = none }


wrongAssembled : Program Plain Int Msg
wrongAssembled =
    assembled { first = init, other = 1 }


fixed : (Line -> ( Int, Cmd Msg )) -> Program Plain Int Msg
fixed first =
    Platform.worker { init = first, update = update, subscriptions = none }


wrongFixed : Program Plain Int Msg
wrongFixed =
    fixed init


rightReadIn : Program Decode.Value (Maybe Line) Msg
rightReadIn =
    Platform.worker
        { init = \value -> ( Decode.decodeValue lineFromJson value |> Result.toMaybe, Cmd.none )
        , update = updateRead
        , subscriptions = none
        }
