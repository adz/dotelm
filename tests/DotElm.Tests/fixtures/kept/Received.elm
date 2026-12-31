module Received exposing (..)

{-| What becomes of a value that comes out of `Json.read`. Nothing is known of the text, so the rule is followed back to
the reader.
-}

import Dict exposing (Dict)
import Json
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


amount : Line -> Int
amount line =
    line.count


rightRead : Decode.Value -> Maybe Line
rightRead value =
    Decode.decodeValue lineFromJson value |> Result.toMaybe


rightReadResult : Decode.Value -> Result Decode.Error Line
rightReadResult value =
    Decode.decodeValue lineFromJson value


rightJsonRead : String -> Result String Line
rightJsonRead text =
    Json.read lineFromJson text


rightLines : String -> List Line
rightLines text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault []


rightAmount : Decode.Value -> Int
rightAmount value =
    case rightRead value of
        Just line ->
            amount line

        Nothing ->
            0


rightAmountInPlace : String -> Int
rightAmountInPlace text =
    case Json.read lineFromJson text of
        Ok line ->
            amount line

        Err _ ->
            0


rightWritten : String -> Encode.Value
rightWritten text =
    case Json.read lineFromJson text of
        Ok line ->
            lineToJson { line | count = 5 }

        Err _ ->
            Encode.null


wrongRead : Decode.Value -> Maybe Line
wrongRead value =
    Decode.decodeValue (Decode.map (\count -> { name = "", count = count }) Decode.int) value |> Result.toMaybe


wrongLess : String -> Result String Line
wrongLess text =
    Json.read lineFromJson text |> Result.map (\line -> { line | count = line.count - 1 })


wrongDefault : String -> Line
wrongDefault text =
    Json.read lineFromJson text |> Result.withDefault { name = "", count = 0 }


wrongAmount : String -> Int
wrongAmount text =
    case Json.read lineFromJson text of
        Ok line ->
            amount { line | count = line.count - 1 }

        Err _ ->
            0


type alias Order =
    deriving Json
    invariant { lines } -> List.length lines < 50
    { lines : List Line, first : Maybe Line }


rightOrder : String -> Maybe Order
rightOrder text =
    Json.read orderFromJson text |> Result.toMaybe


rightFirst : String -> Int
rightFirst text =
    case Json.read orderFromJson text of
        Ok { first } ->
            case first of
                Just line ->
                    amount line

                Nothing ->
                    0

        Err _ ->
            0


rightHead : String -> Int
rightHead text =
    case Json.read (Decode.list lineFromJson) text of
        Ok (line :: others) ->
            case others of
                second :: _ ->
                    amount second

                [] ->
                    amount line

        _ ->
            0


rightTested : String -> Maybe Line
rightTested text =
    case Json.read (Decode.map (\count -> { name = "", count = count }) Decode.int) text of
        Ok plain ->
            if plain.count >= 1 then
                Just plain

            else
                Nothing

        Err _ ->
            Nothing


rightWithDefault : String -> Line
rightWithDefault text =
    Json.read lineFromJson text |> Result.withDefault { name = "", count = 1 }


rightHelper : String -> Int
rightHelper text =
    case parsed text of
        Just line ->
            amount line

        Nothing ->
            0


parsed text =
    Json.read lineFromJson text |> Result.toMaybe


rightAll : String -> Int
rightAll text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.map amount |> List.sum


wrongHelper : String -> Int
wrongHelper text =
    case plainParsed text of
        Just line ->
            amount line

        Nothing ->
            0


plainParsed text =
    Json.read (Decode.map (\count -> { name = "", count = count }) Decode.int) text |> Result.toMaybe


wrongMixed : String -> String -> Int
wrongMixed text other =
    case ( Json.read lineFromJson text, plainParsed other ) of
        ( Ok _, Just line ) ->
            amount line

        _ ->
            0


rightMixed : String -> String -> Int
rightMixed text other =
    case ( Json.read lineFromJson text, plainParsed other ) of
        ( Ok line, Just _ ) ->
            amount line

        _ ->
            0


wrongTested : String -> Maybe Line
wrongTested text =
    case plainParsed text of
        Just plain ->
            if plain.count >= 0 then
                Just plain

            else
                Nothing

        Nothing ->
            Nothing


wrongError : String -> Result Line Int
wrongError text =
    plainParsed text |> Maybe.map Err |> Maybe.withDefault (Ok 1)


wrongAfter : String -> Int
wrongAfter text =
    case Json.read lineFromJson text of
        Ok line ->
            let
                less =
                    { line | count = line.count - 1 }
            in
            amount less

        Err _ ->
            0


wrongEither : Bool -> String -> Maybe Line
wrongEither isPlain text =
    if isPlain then
        plainParsed text

    else
        parsed text


wrongOrder : String -> Maybe Order
wrongOrder text =
    case Json.read orderFromJson text of
        Ok order ->
            Just { order | lines = List.map (\line -> { line | count = 0 }) order.lines }

        Err _ ->
            Nothing


wrongMade : String -> Maybe Order
wrongMade text =
    Json.read (Decode.list lineFromJson) text
        |> Result.toMaybe
        |> Maybe.map (\lines -> { lines = lines, first = Nothing })


rightFolded : String -> Int
rightFolded text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.foldl (\line sum -> sum + amount line) 0


rightMaybeMap : String -> Maybe Int
rightMaybeMap text =
    Json.read lineFromJson text |> Result.toMaybe |> Maybe.map amount


wrongAll : String -> Int
wrongAll text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault [ { name = "", count = 0 } ]
        |> List.map amount
        |> List.sum


wrongFiltered : String -> List Int
wrongFiltered text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.map (\line -> { line | count = line.count - 1 })
        |> List.map amount


rightFiltered : String -> List Int
rightFiltered text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.filter (\line -> line.count > 5)
        |> List.map amount


merge : Line -> Line -> Line
merge first second =
    { first | count = max first.count second.count }


rightMerged : String -> Line
rightMerged text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.foldl merge { name = "", count = 1 }


wrongMerged : String -> Line
wrongMerged text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.foldl merge { name = "", count = 0 }


wrongFolded : String -> Int
wrongFolded text =
    Json.read (Decode.list (Decode.map (\count -> { name = "", count = count }) Decode.int)) text
        |> Result.withDefault []
        |> List.foldl (\line sum -> sum + amount line) 0


wrongFoldedLess : String -> Int
wrongFoldedLess text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.foldl (\line sum -> sum + amount { line | count = line.count - 1 }) 0


wrongSwapped : String -> Int
wrongSwapped text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.foldl (\line last -> { line | count = amount last }) { name = "", count = 0 }
        |> .count


rightInner : String -> List Int
rightInner text =
    Json.read (Decode.list orderFromJson) text
        |> Result.withDefault []
        |> List.concatMap (\{ lines } -> List.map (\line -> amount line) lines)


rightUpdatedField : String -> Maybe Order
rightUpdatedField text =
    case Json.read orderFromJson text of
        Ok order ->
            Just { order | first = Nothing }

        Err _ ->
            Nothing


wrongUpdatedField : String -> Maybe Order
wrongUpdatedField text =
    case Json.read orderFromJson text of
        Ok order ->
            Just { order | first = Just { name = "", count = 0 } }

        Err _ ->
            Nothing


wrongUpdatedLines : String -> Maybe Order
wrongUpdatedLines text =
    case Json.read orderFromJson text of
        Ok order ->
            Just { order | lines = order.lines ++ order.lines }

        Err _ ->
            Nothing


atLeastOne : Line -> Line
atLeastOne line =
    if line.count > 1 then
        { line | count = line.count - 1 }

    else
        line


takeOne line =
    { line | count = line.count - 1 }


rightTwice : String -> Maybe Line
rightTwice text =
    Json.read lineFromJson text |> Result.toMaybe |> Maybe.map (atLeastOne >> atLeastOne)


rightTwiceInRow : String -> List Line
rightTwiceInRow text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.map atLeastOne |> List.map atLeastOne


wrongTwice : String -> Maybe Line
wrongTwice text =
    Json.read lineFromJson text |> Result.toMaybe |> Maybe.map (takeOne >> atLeastOne)


wrongTwiceInRow : String -> Int
wrongTwiceInRow text =
    case Json.read lineFromJson text of
        Ok line ->
            line |> atLeastOne |> takeOne |> atLeastOne |> amount

        Err _ ->
            0


wrongThenRight : String -> Int
wrongThenRight text =
    case Json.read lineFromJson text of
        Ok line ->
            amount line + amount (takeOne line)

        Err _ ->
            0


type Two
    = Two Line { name : String, count : Int }
    | One { name : String, count : Int }



-- Right, but not proved: the rule is in one of the cases.


limitFromTwo : String -> Int
limitFromTwo text =
    case Json.read lineFromJson text |> Result.map (\line -> Two line { line | count = 0 }) of
        Ok (Two line _) ->
            amount line

        _ ->
            0


wrongFromTwo : String -> Int
wrongFromTwo text =
    case Json.read lineFromJson text |> Result.map (\line -> Two line { line | count = 0 }) of
        Ok (Two _ line) ->
            amount line

        _ ->
            0


wrongFromOne : String -> Int
wrongFromOne text =
    case Json.read lineFromJson text |> Result.map (\line -> Two line line) of
        Ok (One line) ->
            amount line

        _ ->
            0


wrongKept : String -> Int
wrongKept text =
    List.foldl
        (\line ( last, sum ) -> ( { line | count = 0 }, sum + amount last ))
        ( { name = "", count = 1 }, 0 )
        (Json.read (Decode.list lineFromJson) text |> Result.withDefault [])
        |> Tuple.second


rightKept : String -> Int
rightKept text =
    List.foldl
        (\line ( last, sum ) -> ( line, sum + amount last ))
        ( { name = "", count = 1 }, 0 )
        (Json.read (Decode.list lineFromJson) text |> Result.withDefault [])
        |> Tuple.second


wrongStart : String -> Int
wrongStart text =
    List.foldl
        (\line ( last, sum ) -> ( line, sum + amount last ))
        ( { name = "", count = 0 }, 0 )
        (Json.read (Decode.list lineFromJson) text |> Result.withDefault [])
        |> Tuple.second


lastOf : a -> List a -> a
lastOf start items =
    case items of
        [] ->
            start

        first :: others ->
            lastOf first others


rightLast : String -> Line
rightLast text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> lastOf { name = "", count = 1 }


wrongLast : String -> Line
wrongLast text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> lastOf { name = "", count = 0 }


wrongOther : String -> String -> Int
wrongOther text other =
    case Json.read lineFromJson text of
        Ok line ->
            case plainParsed other of
                Just plain ->
                    amount line + amount plain

                Nothing ->
                    0

        Err _ ->
            0


wrongPlace : String -> Int
wrongPlace text =
    case Json.read (Decode.list lineFromJson) text |> Result.map (\lines -> ( lines, List.map takeOne lines )) of
        Ok ( _, line :: _ ) ->
            amount line

        _ ->
            0


wrongPair : String -> Int
wrongPair text =
    Json.read lineFromJson text
        |> Result.map (\line -> ( line, takeOne line ))
        |> Result.map (\( _, line ) -> amount line)
        |> Result.withDefault 0


rightPair : String -> Int
rightPair text =
    Json.read lineFromJson text
        |> Result.map (\line -> ( line, takeOne line ))
        |> Result.map (\( line, _ ) -> amount line)
        |> Result.withDefault 0


wrongMap2 : String -> Int
wrongMap2 text =
    let
        lines =
            Json.read (Decode.list lineFromJson) text |> Result.withDefault []
    in
    List.map2 (\_ line -> amount line) lines (List.map takeOne lines) |> List.sum


rightMap2 : String -> Int
rightMap2 text =
    let
        lines =
            Json.read (Decode.list lineFromJson) text |> Result.withDefault []
    in
    List.map2 (\line _ -> amount line) lines (List.map takeOne lines) |> List.sum


wrongUpdatedCount : String -> Maybe Line
wrongUpdatedCount text =
    case Json.read lineFromJson text of
        Ok line ->
            Just { line | count = 0 }

        Err _ ->
            Nothing


rightUpdatedName : String -> Maybe Line
rightUpdatedName text =
    case Json.read lineFromJson text of
        Ok line ->
            Just { line | name = "" }

        Err _ ->
            Nothing


wrongRecursive : Int -> String -> Maybe Line
wrongRecursive times text =
    if times <= 0 then
        Json.read lineFromJson text |> Result.toMaybe

    else
        wrongRecursive (times - 1) text |> Maybe.map takeOne



-- Right, but not proved: that needs the rule of its own result.


limitRecursive : Int -> String -> Maybe Line
limitRecursive times text =
    if times <= 0 then
        Json.read lineFromJson text |> Result.toMaybe

    else
        limitRecursive (times - 1) text |> Maybe.map atLeastOne


rightJoined : String -> Int
rightJoined text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> (List.map atLeastOne >> List.map amount >> List.sum)


wrongJoined : String -> Int
wrongJoined text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> (List.map takeOne >> List.map amount >> List.sum)


wrongJoinedInside : String -> List Int
wrongJoinedInside text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.map (takeOne >> amount)


rightJoinedInside : String -> List Int
rightJoinedInside text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.map (atLeastOne >> amount)


wrongJoinedPlain : List { name : String, count : Int } -> List Int
wrongJoinedPlain lines =
    lines |> List.map (atLeastOne >> amount)


wrongJoinedAlone : { name : String, count : Int } -> Int
wrongJoinedAlone =
    atLeastOne >> amount


wrongGivenOn : List ({ name : String, count : Int } -> Int)
wrongGivenOn =
    List.map (\use -> use) [ amount ]


wrongPartial : List (Line -> Line) -> List { name : String, count : Int } -> List Line
wrongPartial changes lines =
    List.map2 (\change line -> change line) changes lines


wrongLocal : String -> Int
wrongLocal text =
    let
        use change line =
            amount (change line)
    in
    case Json.read lineFromJson text of
        Ok line ->
            use atLeastOne line + use takeOne line

        Err _ ->
            0


wrongInLet : String -> List Int
wrongInLet text =
    let
        asked =
            amount
    in
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.map takeOne |> List.map asked


wrongFoldedJoined : String -> Line
wrongFoldedJoined text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.foldl (\line before -> (atLeastOne >> takeOne) { before | name = line.name }) { name = "", count = 1 }


wrongSorted : String -> List Line
wrongSorted text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.sortBy amount |> List.map takeOne


rightSorted : String -> List Line
rightSorted text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.sortBy amount


wrongGrouped : String -> Dict String Line
wrongGrouped text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.map (\line -> ( line.name, takeOne line ))
        |> Dict.fromList


rightGrouped : String -> Dict String Line
rightGrouped text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.map (\line -> ( line.name, line ))
        |> Dict.fromList


wrongFromDict : String -> Int
wrongFromDict text =
    case
        Json.read (Decode.dict (Decode.map takeOne lineFromJson)) text
            |> Result.withDefault Dict.empty
            |> Dict.get "a"
    of
        Just line ->
            amount line

        Nothing ->
            0


rightFromDict : String -> Int
rightFromDict text =
    case Json.read (Decode.dict lineFromJson) text |> Result.withDefault Dict.empty |> Dict.get "a" of
        Just line ->
            amount line

        Nothing ->
            0


both : Line -> Line -> Int
both first second =
    first.count + second.count


rightBoth : String -> List Int
rightBoth text =
    let
        lines =
            Json.read (Decode.list lineFromJson) text |> Result.withDefault []
    in
    List.map2 both lines (List.map atLeastOne lines)


wrongFirst : String -> List Int
wrongFirst text =
    let
        lines =
            Json.read (Decode.list lineFromJson) text |> Result.withDefault []
    in
    List.map2 both (List.map takeOne lines) lines


wrongSecond : String -> List Int
wrongSecond text =
    let
        lines =
            Json.read (Decode.list lineFromJson) text |> Result.withDefault []
    in
    List.map2 both lines (List.map takeOne lines)


wrongGivenFirst : String -> List Int
wrongGivenFirst text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.map (both { name = "", count = 0 })


rightGivenFirst : String -> List Int
rightGivenFirst text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.map (both { name = "", count = 1 })


wrongAmongRight : Bool -> String -> List Int
wrongAmongRight isPlain text =
    Json.read (Decode.list lineFromJson) text
        |> Result.withDefault []
        |> List.map takeOne
        |> List.map
            (if isPlain then
                amount

             else
                amount
            )
        |> (\all -> List.map amount (Json.read (Decode.list lineFromJson) text |> Result.withDefault []) ++ all)



-- These keep the rule, but can fault on the way


rightCounting : (Line -> Int) -> Decoder Line
rightCounting count =
    Decode.map (\line -> { line | count = max 1 (count line) }) lineFromJson


wrongCounting : (Line -> Int) -> Decoder Line
wrongCounting count =
    Decode.map (\line -> { line | count = max 1 (count { line | count = 0 }) }) lineFromJson


wrongCountingPlain : (Line -> Int) -> Decoder Int
wrongCountingPlain count =
    Decode.map (\line -> count line) (Decode.map takeOne lineFromJson)


rightCounted : String -> Maybe Line
rightCounted text =
    Json.read (rightCounting (\line -> List.length [ line.name ] |> max line.count)) text |> Result.toMaybe


wrongSum : String -> Maybe Line
wrongSum text =
    Json.read (rightCounting (\line -> List.sum [ line.count, line.count ])) text |> Result.toMaybe


wrongDouble : String -> Maybe Line
wrongDouble text =
    Json.read (rightCounting double) text |> Result.toMaybe


double : Line -> Int
double line =
    line.count * 2


wrongModulo : String -> Maybe Line
wrongModulo text =
    Json.read (rightCounting (\line -> modBy (line.count - line.count) 3)) text |> Result.toMaybe


wrongRange : String -> Maybe Line
wrongRange text =
    Json.read (rightCounting (\line -> List.range line.count (line.count |> negate) |> List.length)) text
        |> Result.toMaybe


wrongTodo : String -> Maybe Line
wrongTodo text =
    Json.read (rightCounting (\_ -> Debug.todo "later")) text |> Result.toMaybe


wrongCompared : String -> Maybe Line
wrongCompared text =
    Json.read
        (rightCounting
            (\line ->
                if double == .count then
                    1

                else
                    line.count
            )
        )
        text
        |> Result.toMaybe


wrongMember : String -> Maybe Line
wrongMember text =
    Json.read
        (rightCounting
            (\line ->
                if List.member .count [ double ] then
                    1

                else
                    line.count
            )
        )
        text
        |> Result.toMaybe


wrongGivenDecoder : Decoder Int -> String -> Maybe Line
wrongGivenDecoder decoder text =
    Json.read (Decode.map (\count -> { name = "", count = max 1 count }) decoder) text |> Result.toMaybe


type alias Holding =
    { decoder : Decoder Int }


wrongHeldDecoder : Holding -> String -> Maybe Line
wrongHeldDecoder { decoder } text =
    Json.read (Decode.map (\count -> { name = "", count = max 1 count }) decoder) text |> Result.toMaybe
