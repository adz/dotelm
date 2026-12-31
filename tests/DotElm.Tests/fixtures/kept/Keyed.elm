module Keyed exposing (..)

{-| Rules of the values of a Dict, read and written by derived code and by hand. A wrong one that only shows with more
than 50 of them is not found by trying it.
-}

import Dict exposing (Dict)
import Json
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode exposing (Value)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Stock =
    deriving Json
    invariant { least } -> least >= 0
    { least : Int, lines : Dict String Line }


type alias Stores =
    deriving Json
    { stores : Dict String Stock, spare : Maybe (Dict String Line) }


type alias Groups =
    deriving Json
    invariant { title } -> title /= ""
    { title : String, groups : Dict String (List Line), deep : Dict String (Dict String Line) }


type Place =
    deriving Json
    | Shelf (Dict String Line)
    | Floor Line
    | Nowhere


type alias Plain =
    { name : String, count : Int }


empty : Plain
empty =
    { name = "", count = 0 }


plain : String -> Int -> Plain
plain name count =
    { name = name, count = count }


isLong : Dict String a -> Bool
isLong items =
    Dict.size items > 50


rightReader : Decoder (Dict String Line)
rightReader =
    Decode.dict lineFromJson


rightPairs : Decoder (Dict String Line)
rightPairs =
    Decode.keyValuePairs lineFromJson |> Decode.map Dict.fromList


rightFewer : Decoder (Dict String Line)
rightFewer =
    Decode.dict lineFromJson |> Decode.map (Dict.filter (\name _ -> name /= ""))


rightCounts : Decoder (Dict String Line)
rightCounts =
    Decode.dict (Decode.map (\count -> { name = "", count = max 1 count }) Decode.int)


rightWriter : Dict String Line -> Value
rightWriter lines =
    Encode.dict identity lineToJson lines


rightByMap : Dict String Line -> Dict String Value
rightByMap lines =
    Dict.map (\_ line -> lineToJson line) lines


rightByFold : Dict String Line -> List Value
rightByFold lines =
    Dict.foldr (\_ line rest -> lineToJson line :: rest) [] lines


rightByLists : Dict String (List Line) -> Dict String (List Value)
rightByLists groups =
    Dict.map (\_ lines -> List.map lineToJson lines) groups


rightValues : Dict String Line -> List Line
rightValues lines =
    Dict.values lines


wrongAdded : Decoder (Dict String Line)
wrongAdded =
    Decode.dict lineFromJson |> Decode.map (Dict.insert "" empty)


wrongAddedLate : Decoder (Dict String Line)
wrongAddedLate =
    Decode.dict lineFromJson
        |> Decode.map
            (\lines ->
                if isLong lines then
                    Dict.insert "" empty lines

                else
                    lines
            )


wrongCounts : Decoder (Dict String Line)
wrongCounts =
    Decode.dict (Decode.map (plain "") Decode.int)


wrongPairs : Decoder (Dict String Line)
wrongPairs =
    Decode.keyValuePairs Decode.int
        |> Decode.map (List.map (\( name, count ) -> ( name, plain name count )))
        |> Decode.map Dict.fromList


wrongLess : Decoder (Dict String Line)
wrongLess =
    Decode.dict lineFromJson |> Decode.map (Dict.map (\_ line -> { line | count = line.count - 1 }))


wrongUnion : Decoder (Dict String Line)
wrongUnion =
    Decode.map2 Dict.union (Decode.dict lineFromJson) (Decode.map (Dict.map plain) (Decode.dict Decode.int))


wrongUpdate : Decoder (Dict String Line)
wrongUpdate =
    Decode.dict lineFromJson |> Decode.map (Dict.update "" (\_ -> Just empty))


wrongInside : Decoder Stock
wrongInside =
    Decode.map (\counts -> { least = 0, lines = Dict.map plain counts }) (Decode.dict Decode.int)


wrongLeast : Decoder Stock
wrongLeast =
    Decode.map2 (\least lines -> { least = least, lines = lines }) Decode.int (Decode.dict lineFromJson)


wrongSpare : Decoder Stores
wrongSpare =
    Decode.map (\count -> { stores = Dict.empty, spare = Just (Dict.singleton "" (plain "" count)) }) Decode.int


wrongDeep : Decoder Groups
wrongDeep =
    Decode.dict (Decode.dict Decode.int)
        |> Decode.map
            (\deep -> { title = "a", groups = Dict.empty, deep = Dict.map (\_ counts -> Dict.map plain counts) deep })


wrongShelf : Decoder Place
wrongShelf =
    Decode.map (\counts -> Shelf (Dict.map plain counts)) (Decode.dict Decode.int)


wrongWriter : Dict String Plain -> Value
wrongWriter lines =
    Encode.dict identity lineToJson lines


wrongByMap : Dict String Int -> Dict String Value
wrongByMap counts =
    Dict.map (\name count -> lineToJson (plain name count)) counts


wrongLater : Dict String Int -> Dict String Value
wrongLater counts =
    counts |> Dict.map plain |> Dict.map (\_ line -> lineToJson line)


wrongLate : Dict String Line -> Dict String Value
wrongLate lines =
    if isLong lines then
        Dict.map (\_ _ -> lineToJson empty) lines

    else
        Dict.map (\_ line -> lineToJson line) lines


wrongLateItem : Dict String Line -> Dict String Value
wrongLateItem lines =
    Dict.map
        (\_ line ->
            if isLong lines then
                lineToJson empty

            else
                lineToJson line
        )
        lines


wrongLateMade : Dict String Line -> Dict String Value
wrongLateMade lines =
    let
        made =
            if isLong lines then
                Dict.map (\name _ -> plain name 0) lines

            else
                lines
    in
    Dict.map (\_ line -> lineToJson line) made


wrongFold : Dict String Int -> List Value
wrongFold counts =
    Dict.foldr (\name count rest -> lineToJson (plain name count) :: rest) [] counts


wrongRest : Dict String Line -> Value
wrongRest lines =
    Dict.foldr (\_ line _ -> lineToJson { line | count = line.count - 1 }) Encode.null lines


wrongKey : Dict String Line -> Dict String Value
wrongKey lines =
    Dict.map (\name line -> lineToJson { line | count = String.length name }) lines


wrongKeyOnly : Dict String Int -> Dict String Value
wrongKeyOnly counts =
    Dict.map (\name _ -> lineToJson (plain name (String.length name))) counts


wrongLongKey : Dict String Line -> Dict String Value
wrongLongKey lines =
    Dict.map
        (\name line ->
            if String.length name > 50 then
                lineToJson empty

            else
                lineToJson line
        )
        lines


wrongLists : Dict String (List Int) -> Dict String (List Value)
wrongLists groups =
    Dict.map (\_ counts -> List.map (plain "" >> lineToJson) counts) groups


wrongStock : Dict String Line -> Dict String Int -> Dict String Value
wrongStock lines counts =
    Dict.map (\_ least -> stockToJson { least = least, lines = lines }) counts


wrongStockInside : Dict String (Dict String Int) -> Dict String Value
wrongStockInside stores =
    Dict.map (\_ counts -> stockToJson { least = 0, lines = Dict.map plain counts }) stores


wrongSecondRule : Dict String Plain -> Value
wrongSecondRule lines =
    stockToJson { least = 0, lines = lines }


wrongLateValue : Dict String Line -> List Line
wrongLateValue lines =
    if isLong lines then
        empty :: Dict.values lines

    else
        Dict.values lines


{-| These have the same items, and are equal, though they were made in another order.
-}
wrongOrder : Int -> Int -> Bool
wrongOrder one two =
    ensures not result
    (Dict.singleton "a" one |> Dict.insert "b" two) == (Dict.singleton "b" two |> Dict.insert "a" one)
