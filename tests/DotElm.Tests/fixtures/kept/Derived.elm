module Derived exposing (..)

import Array exposing (Array)
import Dict exposing (Dict)
import Json
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Task exposing (Task)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Weak =
    deriving Json
    invariant { count } -> count >= 0
    { name : String, count : Int }


type alias Span =
    deriving Json
    invariant { from } -> from >= 0
    invariant { from, to } -> from <= to
    { from : Int, to : Int }


type alias Order =
    deriving Json
    { id : Int, held : Line, more : List Line, note : Maybe Line }


type Payment =
    deriving Json
    | Goods Line
    | Split Int Payment


empty : { name : String, count : Int }
empty =
    { name = "", count = 0 }


unchecked : Decoder { name : String, count : Int }
unchecked =
    Decode.map2 (\name count -> { name = name, count = count })
        (Decode.field "name" Decode.string)
        (Decode.field "count" Decode.int)


pick : Decoder a -> Decoder a -> Decoder a
pick _ second =
    second


change : (a -> a) -> Decoder a -> Decoder a
change by =
    Decode.map by


repeated : Int -> Decoder a -> Decoder a -> Decoder a
repeated times first last =
    if times <= 0 then
        last

    else
        repeated (times - 1) last first



-- READERS


rightOrder : Decoder Order
rightOrder =
    Decode.map4 (\id held more note -> { id = id, held = held, more = more, note = note })
        Decode.int
        lineFromJson
        (Decode.list lineFromJson)
        (Json.optional "note" lineFromJson)


rightPlain : Decoder Line
rightPlain =
    Json.oneOf [ ( "one", { name = "", count = 1 } ) ] [ ( "line", lineFromJson ) ]


rightWeak : Decoder Weak
rightWeak =
    Decode.map identity lineFromJson


rightSpan : Decoder Span
rightSpan =
    Decode.map (\to -> { from = 0, to = max 0 to }) Decode.int


wrongAlias : Decoder Line
wrongAlias =
    unchecked


wrongNull : Decoder Line
wrongNull =
    Decode.null empty


wrongSucceed : Decoder Line
wrongSucceed =
    Decode.succeed empty


wrongAt : Decoder Line
wrongAt =
    Decode.at [ "a", "b" ] unchecked


wrongIndex : Decoder Line
wrongIndex =
    Decode.index 1 unchecked


wrongField : Decoder Line
wrongField =
    Decode.field "a" unchecked


wrongOneOf : Decoder Line
wrongOneOf =
    Decode.oneOf [ lineFromJson, unchecked ]


wrongArray : Decoder (Array Line)
wrongArray =
    Decode.array unchecked


wrongList : Decoder (List Line)
wrongList =
    Decode.list unchecked


wrongDict : Decoder (Dict String Line)
wrongDict =
    Decode.dict unchecked


wrongPairs : Decoder (List ( String, Line ))
wrongPairs =
    Decode.keyValuePairs unchecked


wrongOneOrMore : Decoder (List Line)
wrongOneOrMore =
    Decode.oneOrMore (::) unchecked


wrongNullable : Decoder (Maybe Line)
wrongNullable =
    Decode.nullable unchecked


wrongMaybe : Decoder (Maybe Line)
wrongMaybe =
    Decode.maybe unchecked


wrongAndThen : Decoder Line
wrongAndThen =
    Decode.int |> Decode.andThen (\count -> Decode.succeed { name = "", count = count })


wrongMap3 : Decoder Line
wrongMap3 =
    Decode.map3 (\_ name count -> { name = name, count = count }) lineFromJson Decode.string Decode.int


wrongLazy : Decoder Line
wrongLazy =
    Decode.lazy (\_ -> unchecked)


wrongChanged : Decoder Line
wrongChanged =
    lineFromJson |> Decode.map (\line -> { line | count = line.count - 1 })


wrongSteps : Decoder Line
wrongSteps =
    Decode.succeed (\name count -> { name = name, count = count }) |> Json.and Decode.string |> Json.and Decode.int


wrongChecked : Decoder Line
wrongChecked =
    Decode.succeed (Ok empty) |> Json.checked


wrongDefault : Decoder Line
wrongDefault =
    Decode.map2 lineFrom Decode.string Decode.int |> Decode.map (Result.withDefault empty)


wrongOptional : Decoder (Maybe Line)
wrongOptional =
    Json.optional "line" unchecked


wrongPlain : Decoder Line
wrongPlain =
    Json.oneOf [ ( "none", empty ) ] [ ( "line", lineFromJson ) ]


wrongFilled : Decoder Line
wrongFilled =
    Json.oneOf [] [ ( "line", lineFromJson ), ( "other", unchecked ) ]


wrongNested : Decoder Line
wrongNested =
    Decode.succeed unchecked |> Decode.andThen identity


wrongPicked : Decoder Line
wrongPicked =
    pick lineFromJson unchecked


wrongRepeated : Decoder Line
wrongRepeated =
    repeated 3 lineFromJson unchecked


wrongByChange : Decoder Line
wrongByChange =
    change (\line -> { line | count = 0 }) lineFromJson


wrongWeak : Decoder Line
wrongWeak =
    weakFromJson


wrongWeakMapped : Decoder Line
wrongWeakMapped =
    Decode.map identity weakFromJson


wrongSpan : Decoder Span
wrongSpan =
    Decode.map (\from -> { from = from, to = from }) Decode.int


wrongSpanHalf : Decoder Span
wrongSpanHalf =
    spanFromJson |> Decode.map (\span -> { span | to = span.to - 1 })


wrongOrder : Decoder Order
wrongOrder =
    Decode.map4 (\id held more note -> { id = id, held = held, more = more, note = note })
        Decode.int
        lineFromJson
        (Decode.list unchecked)
        (Decode.succeed Nothing)


wrongOrderNote : Decoder Order
wrongOrderNote =
    orderFromJson |> Decode.map (\order -> { order | note = Just empty })


wrongPayment : Decoder Payment
wrongPayment =
    Decode.map2 Split Decode.int (Decode.map Goods unchecked)


wrongPaymentDeep : Decoder Payment
wrongPaymentDeep =
    paymentFromJson |> Decode.map (\payment -> Split 1 (Split 2 (Goods { name = "", count = 0 })))


wrongFirst : Decoder Line
wrongFirst =
    Decode.oneOf [ Decode.lazy (\_ -> wrongOther), lineFromJson ]


wrongOther : Decoder Line
wrongOther =
    Decode.oneOf [ Decode.lazy (\_ -> wrongFirst), unchecked ]


wrongCounted : Int -> Decoder Line
wrongCounted times =
    if times <= 0 then
        unchecked

    else
        wrongCounted (times - 1)


wrongError : Decoder (Result Line Int)
wrongError =
    Decode.map Err unchecked


wrongTask : Task String (List Line)
wrongTask =
    Task.sequence [ Task.succeed empty ]


wrongTaskError : Task Line Int
wrongTaskError =
    Task.fail empty



-- READ


wrongRead : String -> Result String Line
wrongRead text =
    Json.read unchecked text


wrongReadPointFree : String -> Result String Line
wrongReadPointFree =
    Json.read unchecked


wrongReadDefault : String -> Line
wrongReadDefault text =
    Json.read lineFromJson text |> Result.withDefault empty


wrongReadAll : String -> Result (List Json.Problem) Line
wrongReadAll text =
    Json.readAll unchecked lineProblems text


wrongEnsures : String -> Int
wrongEnsures text =
    ensures result >= 1
    case Json.read weakFromJson text of
        Ok line ->
            line.count

        Err _ ->
            1



-- WRITERS


rightWritten : Line -> Encode.Value
rightWritten line =
    Encode.list lineToJson [ line, { line | name = "" } ]


rightWrittenRead : Decoder Encode.Value
rightWrittenRead =
    Decode.map lineToJson lineFromJson


rightWrittenDeep : Line -> Encode.Value
rightWrittenDeep line =
    paymentToJson (Split 1 (Split 2 (Goods line)))


wrongWrite : String
wrongWrite =
    Json.write lineToJson empty


wrongToJson : Encode.Value
wrongToJson =
    lineToJson empty


wrongEncodeList : Encode.Value
wrongEncodeList =
    Encode.list lineToJson [ empty ]


wrongEncodeArray : Encode.Value
wrongEncodeArray =
    Encode.array lineToJson (Array.fromList [ empty ])


wrongEncodeDict : Encode.Value
wrongEncodeDict =
    Encode.dict identity lineToJson (Dict.singleton "a" empty)


wrongEncodeMapped : Encode.Value
wrongEncodeMapped =
    [ empty ] |> List.map lineToJson |> Encode.list identity


wrongEncodeRead : Decoder Encode.Value
wrongEncodeRead =
    Decode.map lineToJson unchecked


wrongPaymentWritten : Encode.Value
wrongPaymentWritten =
    paymentToJson (Goods empty)


wrongPaymentWrittenDeep : Encode.Value
wrongPaymentWrittenDeep =
    paymentToJson (Split 1 (Goods empty))


wrongOrderWritten : Encode.Value
wrongOrderWritten =
    orderToJson { id = 1, held = { name = "", count = 1 }, more = [ empty ], note = Nothing }


wrongWriter : { name : String, count : Int } -> Encode.Value
wrongWriter =
    lineToJson


wrongWriterChanged : Line -> Encode.Value
wrongWriterChanged line =
    lineToJson { line | count = line.count - 1 }
