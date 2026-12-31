module Carried exposing (..)

import Carriers exposing (Codec, Cont, Loop(..), Pair, Phantom, Swap, Writer)
import Json
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Task exposing (Task)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Order =
    deriving Json
    invariant { id } -> id >= 1
    { id : Int, held : Line }


type alias Plain =
    { name : String, count : Int }


empty : Plain
empty =
    { name = "", count = 0 }


one : Plain
one =
    { name = "", count = 1 }


unchecked : Decoder Plain
unchecked =
    Decode.map2 Plain (Decode.field "name" Decode.string) (Decode.field "count" Decode.int)


amount : Line -> Int
amount line =
    line.count


next : Line -> Decoder Line
next line =
    Decode.succeed line


countLater : Line -> Decoder Int
countLater line =
    Decode.succeed line.count



-- A CODEC


rightEncode : Encode.Value
rightEncode =
    Carriers.encode (Carriers.codec lineFromJson lineToJson) one


wrongEncode : Encode.Value
wrongEncode =
    Carriers.encode (Carriers.codec lineFromJson lineToJson) empty


rightEncodeEach : Line -> List Encode.Value
rightEncodeEach line =
    [ line ] |> List.map (Carriers.encode (Carriers.codec lineFromJson lineToJson))


wrongEncodeEach : List Encode.Value
wrongEncodeEach =
    [ empty ] |> List.map (Carriers.encode (Carriers.codec lineFromJson lineToJson))


wrongUnsigned =
    Carriers.codec lineFromJson lineToJson


wrongPlain : Codec Plain
wrongPlain =
    Carriers.codec lineFromJson lineToJson


rightReader : Decoder Line
rightReader =
    Carriers.readerOf (Carriers.codec lineFromJson (\_ -> Encode.null))


wrongReader : Codec Line
wrongReader =
    Carriers.codec unchecked (\_ -> Encode.null)



-- A WRITER


rightWriter : Encode.Value
rightWriter =
    Carriers.writeAll (Carriers.writer lineToJson) [ one ]


wrongWriter : Encode.Value
wrongWriter =
    Carriers.writeAll (Carriers.writer lineToJson) [ one, empty ]


wrongContramap : Encode.Value
wrongContramap =
    Carriers.writeAll (Carriers.contramap (\count -> { name = "", count = count }) (Carriers.writer lineToJson)) [ 0 ]


wrongWriterRead : Decoder (Writer Plain)
wrongWriterRead =
    Carriers.writerRead lineFromJson lineToJson


wrongWriterReadUsed : Decoder Encode.Value
wrongWriterReadUsed =
    Carriers.writerRead lineFromJson lineToJson |> Decode.map (\found -> Carriers.writeAll found [ empty ])



-- WHAT A FUNCTION GIVES TO THE ONE THAT IT IS GIVEN


rightCont : Cont Line Int
rightCont =
    Carriers.cont (\go -> go one)


wrongCont : Cont Line Int
wrongCont =
    Carriers.cont (\go -> go empty)


rightContBranch : Int -> Cont Line Int
rightContBranch count =
    Carriers.cont
        (\go ->
            if count >= 1 then
                go { name = "", count = count }

            else
                Decode.fail ""
        )


wrongContBranch : Int -> Cont Line Int
wrongContBranch count =
    Carriers.cont
        (\go ->
            if count >= 1 then
                go { name = "", count = count }

            else
                go { name = "", count = 1 - count - 1 }
        )


wrongContTwice : Cont Line Int
wrongContTwice =
    Carriers.cont (\go -> go one |> Decode.andThen (\_ -> go empty))


wrongContRenamed : Cont Line Int
wrongContRenamed =
    Carriers.cont
        (\go ->
            let
                again =
                    go
            in
            again empty
        )


wrongContRead : Cont Line Int
wrongContRead =
    Carriers.cont (\go -> unchecked |> Decode.andThen (\line -> go line))


wrongContPassed : Cont Line Int
wrongContPassed =
    Carriers.cont (\go -> Decode.andThen go unchecked)


startWith : item -> (item -> Decoder made) -> Decoder made
startWith item go =
    go item


rightContNamed : Cont Line Int
rightContNamed =
    Carriers.cont (startWith one)


wrongContNamed : Cont Line Int
wrongContNamed =
    Carriers.cont (startWith empty)


startEmpty : (Plain -> Decoder Int) -> Decoder Int
startEmpty go =
    go empty


wrongContOwn : Cont Line Int
wrongContOwn =
    Carriers.cont startEmpty


rightRun : Decoder Int
rightRun =
    Carriers.run (Carriers.cont (\go -> go one)) countLater


wrongRun : Decoder Int
wrongRun =
    Carriers.run (Carriers.cont (\go -> go empty)) countLater


wrongRunLine : Decoder Line
wrongRunLine =
    Carriers.run (Carriers.cont (\go -> go empty)) next


wrongHandOver : Decoder Int
wrongHandOver =
    Carriers.handOver (\go -> go empty) countLater



-- NOTHING, OR THE OTHER ONE


wrongRecast : Decoder Line
wrongRecast =
    Carriers.recast (Carriers.phantom lineFromJson) unchecked


wrongPhantom : Phantom Line -> Decoder Line
wrongPhantom tag =
    Carriers.recast tag unchecked


rightSecond : Decoder Line
rightSecond =
    Carriers.second (Carriers.pair unchecked lineFromJson)


wrongSecond : Decoder Line
wrongSecond =
    Carriers.second (Carriers.pair lineFromJson unchecked)


rightSwapped : Swap Plain Line
rightSwapped =
    Carriers.swap (Carriers.pair lineFromJson unchecked)


wrongSwapped : Swap Line Plain
wrongSwapped =
    Carriers.swap (Carriers.pair lineFromJson unchecked)


wrongSwappedBack : Swap Line Plain -> Pair Line Line
wrongSwappedBack swapped =
    Carriers.swapBack swapped



-- WHAT GOES ON FROM WHAT IT MADE


rightLoop : Decoder Line
rightLoop =
    Carriers.loop
        (\line ->
            if line.count > 5 then
                Decode.succeed (Done line)

            else
                Decode.succeed (Again { line | count = line.count + 1 })
        )
        empty


wrongLoop : Decoder Line
wrongLoop =
    Carriers.loop
        (\line ->
            if line.count < 5 then
                Decode.succeed (Done line)

            else
                Decode.succeed (Again { line | count = line.count - 6 })
        )
        one


wrongLoopStart : Decoder Line
wrongLoopStart =
    Carriers.loop (\line -> Decode.succeed (Done line)) empty


rightFold : Decoder Line
rightFold =
    Carriers.fold (\line _ -> line) one lineFromJson


wrongFold : Decoder Line
wrongFold =
    Carriers.fold (\count line -> { line | count = count }) one Decode.int


wrongFoldStart : Decoder Int
wrongFoldStart =
    Carriers.fold (\line _ -> line) empty lineFromJson |> Decode.map amount



-- A MAKER WITH A RULE OF ITS OWN


wrongHeld : Decoder Order
wrongHeld =
    Decode.succeed orderFrom |> Json.and Decode.int |> Json.and unchecked |> Json.checked


wrongHeldFirst : Decoder Order
wrongHeldFirst =
    Decode.succeed (\held id -> orderFrom id held) |> Json.and unchecked |> Json.and Decode.int |> Json.checked


wrongHeldWithout : Decoder Order
wrongHeldWithout =
    Decode.map2 (\id held -> { id = id, held = held }) Decode.int lineFromJson


wrongHeldDefault : Decoder Order
wrongHeldDefault =
    Decode.map (orderFrom 1 >> Result.withDefault { id = 1, held = empty }) lineFromJson


wrongHeldNamed : Decoder Order
wrongHeldNamed =
    let
        make =
            orderFrom 1
    in
    Decode.map make unchecked |> Json.checked


wrongApplied : Decoder Int
wrongApplied =
    Decode.map2 (|>) unchecked (Decode.succeed amount)


wrongTaskError : Task Never Line
wrongTaskError =
    Task.fail empty |> Task.onError Task.succeed


wrongCommand : Cmd Int
wrongCommand =
    Task.perform amount (Task.succeed empty)
