module Shares exposing (..)

{-| What is written with a codec that another definition made: `right` has to be proved and `wrong` refused.
A codec that goes where nobody can follow it is `lost`, and refused there.
-}

import Carriers exposing (Codec, Writer)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode exposing (Value)
import Shared exposing (Line, Plain, Setup, empty, lineCodec, lineWriter, one)


amount : Line -> Int
amount line =
    line.count


rightEncode : Line -> Value
rightEncode line =
    Carriers.encode lineCodec line


rightOne : Value
rightOne =
    Carriers.encode lineCodec one


rightPartial : Line -> Value
rightPartial =
    Carriers.encode lineCodec


rightReader : Decoder Line
rightReader =
    Carriers.readerOf lineCodec


rightAgain : Codec Line
rightAgain =
    lineCodec


rightPiped : Line -> Value
rightPiped line =
    line |> Carriers.encode lineCodec


rightLet : Line -> Value
rightLet line =
    let
        mine =
            lineCodec
    in
    Carriers.encode mine line


rightGiven : Codec Line -> Line -> Value
rightGiven codec line =
    Carriers.encode codec line


rightPassed : Line -> Value
rightPassed line =
    rightGiven lineCodec line


rightSetup : Line -> Value
rightSetup line =
    Carriers.encode Shared.setup.codec line


rightSetupGiven : Setup -> Line -> Value
rightSetupGiven { codec } line =
    Carriers.encode codec line


rightEach : List Line -> List Value
rightEach lines =
    List.map (Carriers.encode lineCodec) lines


rightWriteAll : List Line -> Value
rightWriteAll lines =
    Carriers.writeAll lineWriter lines


rightApply : (Line -> Int) -> Line -> Int
rightApply give line =
    give line


rightApplied : Line -> Int
rightApplied line =
    rightApply amount line


rightChosen : Bool -> Line -> Value
rightChosen isBig line =
    Carriers.encode
        (if isBig then
            lineCodec

         else
            rightAgain
        )
        line


lostWithoutSignature =
    lineCodec


wrongEncode : Value
wrongEncode =
    Carriers.encode lineCodec empty


useWithoutSignature : Value
useWithoutSignature =
    Carriers.encode lostWithoutSignature empty


wrongPlainCodec : Codec Plain
wrongPlainCodec =
    lineCodec


wrongPartial : Plain -> Value
wrongPartial =
    Carriers.encode lineCodec


wrongPiped : Plain -> Value
wrongPiped plain =
    plain |> Carriers.encode lineCodec


wrongLet : Plain -> Value
wrongLet plain =
    let
        mine =
            lineCodec
    in
    Carriers.encode mine plain


wrongLetFunction : Plain -> Value
wrongLetFunction plain =
    let
        write codec =
            Carriers.encode codec plain
    in
    write lineCodec


wrongGiven : Codec Line -> Plain -> Value
wrongGiven codec plain =
    Carriers.encode codec plain


hiding : Codec Line -> Plain -> Value
hiding codec plain =
    Maybe.map (\inner -> Carriers.encode inner plain) (Just codec) |> Maybe.withDefault Encode.null


looseGiven : Codec Plain -> Value
looseGiven codec =
    Carriers.encode codec empty


wrongLoose : Value
wrongLoose =
    looseGiven lineCodec


anyGiven : Codec a -> a -> Value
anyGiven codec item =
    Carriers.encode codec item


wrongAny : Value
wrongAny =
    anyGiven lineCodec empty


rightAny : Value
rightAny =
    anyGiven lineCodec one


wrongSetup : Value
wrongSetup =
    Carriers.encode Shared.setup.codec empty


wrongSetupGiven : Setup -> Value
wrongSetupGiven { codec } =
    Carriers.encode codec empty


wrongSetupGivenDot : Setup -> Value
wrongSetupGivenDot given =
    Carriers.encode given.codec empty


wrongSetupAccess : Value
wrongSetupAccess =
    Carriers.encode (.codec Shared.setup) empty


wrongEach : List Plain -> List Value
wrongEach items =
    List.map (Carriers.encode lineCodec) items


wrongEachCodec : List Value
wrongEachCodec =
    List.map (\codec -> Carriers.encode codec empty) [ lineCodec ]


wrongMaybe : Maybe Value
wrongMaybe =
    Just lineCodec |> Maybe.map (\codec -> Carriers.encode codec empty)


wrongCase : Value
wrongCase =
    case Just lineCodec of
        Just codec ->
            Carriers.encode codec empty

        Nothing ->
            Encode.null


wrongTuple : Value
wrongTuple =
    case ( lineCodec, 1 ) of
        ( codec, _ ) ->
            Carriers.encode codec empty


wrongWriteAll : List Plain -> Value
wrongWriteAll items =
    Carriers.writeAll lineWriter items


wrongContramap : Writer Plain
wrongContramap =
    Carriers.contramap identity lineWriter


wrongContramapUsed : Value
wrongContramapUsed =
    Carriers.writeAll (Carriers.contramap (\count -> { name = "", count = count }) lineWriter) [ 0 ]


lostToArgument : (Codec Line -> Value) -> Value
lostToArgument use =
    use lineCodec


useToArgument : Value
useToArgument =
    lostToArgument (\codec -> Carriers.encode codec empty)


useToArgumentWell : Value
useToArgumentWell =
    lostToArgument (\codec -> Carriers.encode codec one)


wrongApply : (Line -> Int) -> Plain -> Int
wrongApply give plain =
    give plain


wrongApplyLate : (Line -> Int) -> Plain -> Int
wrongApplyLate give plain =
    List.map give [ plain ] |> List.sum


looseApply : (Plain -> Int) -> Int
looseApply give =
    give empty


wrongLooseApply : Int
wrongLooseApply =
    looseApply amount


type Held
    = Held (Codec Line)


lostInType : Held
lostInType =
    Held lineCodec


openType : Held -> Value
openType given =
    case given of
        Held codec ->
            Carriers.encode codec empty


useInType : Value
useInType =
    openType lostInType


wrongFlip : Value
wrongFlip =
    (\codec -> Carriers.encode codec empty) lineCodec


wrongCompose : Plain -> Value
wrongCompose =
    identity >> Carriers.encode lineCodec


wrongLazy : () -> Value
wrongLazy _ =
    Carriers.encode lineCodec empty


wrongChosen : Bool -> Value
wrongChosen isBig =
    Carriers.encode
        (if isBig then
            lineCodec

         else
            Carriers.codec (Decode.succeed empty) (\_ -> Encode.null)
        )
        empty


wrongReaderMix : Codec Line
wrongReaderMix =
    Carriers.codec (Decode.succeed empty) Shared.lineToJson


type alias Weak =
    invariant { count } -> count >= 0
    { name : String, count : Int }


wrongWeak : Weak -> Value
wrongWeak weak =
    Carriers.encode lineCodec weak


wrongWeakCodec : Codec Weak
wrongWeakCodec =
    lineCodec


wrongMany : List Line -> Value
wrongMany lines =
    if List.length lines > 50 then
        Carriers.encode lineCodec empty

    else
        Encode.null


type alias Box item =
    { codec : Codec item, item : item }


wrongBox : Value
wrongBox =
    writeBox { codec = lineCodec, item = empty }


rightBox : Value
rightBox =
    writeBox { codec = lineCodec, item = one }


writeBox : Box a -> Value
writeBox { codec, item } =
    Carriers.encode codec item


codecs : List (Codec Line)
codecs =
    [ lineCodec, Carriers.codec Shared.lineFromJson Shared.lineToJson ]


wrongCodecs : List Value
wrongCodecs =
    List.map (\codec -> Carriers.encode codec empty) codecs


lostInList : List Value
lostInList =
    List.map (\codec -> Carriers.encode codec one) codecs


wrongMap2 : List Value
wrongMap2 =
    List.map2 Carriers.encode codecs [ empty ]


lostInMap2 : List Value
lostInMap2 =
    List.map2 Carriers.encode codecs [ one ]


codecFor : Int -> Codec Line
codecFor number =
    if number > 3 then
        lineCodec

    else
        Carriers.codec Shared.lineFromJson Shared.lineToJson


wrongFor : Int -> Value
wrongFor number =
    Carriers.encode (codecFor number) empty


rightFor : Int -> Value
rightFor number =
    Carriers.encode (codecFor number) one


wrongOperator : Value
wrongOperator =
    (|>) empty (Carriers.encode lineCodec)


wrongRecursive : Int -> Value
wrongRecursive number =
    if number <= 0 then
        Carriers.encode lineCodec empty

    else
        wrongRecursive (number - 1)


countDown : Int -> Codec Line -> { name : String, count : Int } -> Value
countDown number codec plain =
    if number <= 0 then
        Carriers.encode codec { plain | count = 1 }

    else
        countDown (number - 1) codec plain


wrongCountDown : Int -> Codec Line -> Plain -> Value
wrongCountDown number codec plain =
    if number <= 0 then
        Carriers.encode codec plain

    else
        wrongCountDown (number - 1) codec plain


wrongLetSigned : Value
wrongLetSigned =
    let
        mine : Codec Plain
        mine =
            lineCodec
    in
    Carriers.encode mine empty


wrongUpdated : Setup -> Value
wrongUpdated setup =
    Carriers.encode { setup | name = "" }.codec empty


wrongResult : Result String Value
wrongResult =
    Ok lineCodec |> Result.map (\codec -> Carriers.encode codec empty)


lostHidden : Value
lostHidden =
    hiding lineCodec empty


rightUpdated : Setup -> Value
rightUpdated setup =
    Carriers.encode { setup | name = "" }.codec one


wrongReplaced : Setup -> Value
wrongReplaced setup =
    Carriers.encode { setup | codec = lineCodec }.codec empty


wrongKeptField : Value
wrongKeptField =
    let
        original =
            Shared.setup

        changed =
            { original | name = "other" }
    in
    Carriers.encode changed.codec empty


hiddenIn : Codec Line -> Value
hiddenIn codec =
    [ codec ] |> List.map (\inner -> Carriers.encode inner empty) |> Encode.list identity


wrongHiddenIn : Value
wrongHiddenIn =
    hiddenIn lineCodec


wrongHiddenFar : Value
wrongHiddenFar =
    passOn lineCodec


passOn : Codec Line -> Value
passOn codec =
    hiddenIn codec


wrongHiddenPiece : Value
wrongHiddenPiece =
    hiddenIn Shared.setup.codec


wrongHiddenMade : Value
wrongHiddenMade =
    hiddenIn (Carriers.codec Shared.lineFromJson Shared.lineToJson)


wrongHiddenFunction : Value
wrongHiddenFunction =
    [ 1, 2 ] |> List.map (\_ -> hiddenIn lineCodec) |> Encode.list identity
