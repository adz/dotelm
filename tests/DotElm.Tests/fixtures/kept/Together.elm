module Together exposing (..)

{-| Rules of the items of a list, through functions that call themselves. A wrong one that only shows with more than 50
items is not found by trying it.
-}


type alias Line =
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Plain =
    { name : String, count : Int }


empty : Plain
empty =
    { name = "", count = 0 }


one : Plain
one =
    { name = "", count = 1 }


isLong : List a -> Bool
isLong items =
    List.length items > 50


together : List (Result String a) -> Result String (List a)
together items =
    case items of
        [] ->
            Ok []

        first :: rest ->
            case first of
                Err problem ->
                    Err problem

                Ok item ->
                    case together rest of
                        Err problem ->
                            Err problem

                        Ok many ->
                            Ok (item :: many)


put : a -> List a -> List a
put last items =
    case items of
        [] ->
            [ last ]

        item :: rest ->
            item :: put last rest


second : List a -> List a -> List a
second given other =
    case given of
        [] ->
            other

        _ :: rest ->
            second rest other



-- FOR ANY TYPE


rightAll : List (Result String Line) -> Result String (List Line)
rightAll items =
    together items


wrongAll : List (Result String Plain) -> Result String (List Line)
wrongAll items =
    together items


wrongAllMade : List (Result String Line) -> Result String (List Line)
wrongAllMade _ =
    Ok [ empty ]


wrongAllMore : List (Result String Line) -> Result String (List Line)
wrongAllMore items =
    if isLong items then
        together (Ok empty :: items)

    else
        together items


wrongAllAfter : List (Result String Line) -> Result String (List Line)
wrongAllAfter items =
    if isLong items then
        together items |> Result.map ((::) empty)

    else
        together items


rightPut : Line -> List Line -> List Line
rightPut line items =
    put line items


wrongPut : Plain -> List Line -> List Line
wrongPut line items =
    put line items


wrongPutLate : List Line -> List Line
wrongPutLate items =
    if isLong items then
        put empty items

    else
        items


wrongSecond : List Line -> List Plain -> List Line
wrongSecond given other =
    second given other


wrongSecondLate : List Line -> List Plain -> List Line
wrongSecondLate given other =
    if isLong given then
        second given other

    else
        given



-- WITH THE TYPE IN ITS OWN SIGNATURE


rightOwn : List (Result String Line) -> Result String (List Line)
rightOwn items =
    case items of
        [] ->
            Ok []

        first :: rest ->
            case first of
                Err problem ->
                    Err problem

                Ok item ->
                    case rightOwn rest of
                        Err problem ->
                            Err problem

                        Ok many ->
                            Ok (item :: many)


wrongOwn : List (Result String Line) -> Result String (List Line)
wrongOwn items =
    case items of
        [] ->
            Ok []

        first :: rest ->
            case first of
                Err problem ->
                    Err problem

                Ok item ->
                    case wrongOwn rest of
                        Err problem ->
                            Err problem

                        Ok many ->
                            if isLong items then
                                Ok ({ item | count = item.count - 1 } :: many)

                            else
                                Ok (item :: many)


wrongOwnRest : List Line -> List Line
wrongOwnRest items =
    case items of
        [] ->
            []

        first :: rest ->
            if isLong items then
                first :: wrongOwnRest (rest |> List.map (\item -> { item | count = 0 }))

            else
                first :: wrongOwnRest rest


rightPairs : List ( String, Line ) -> List Line
rightPairs pairs =
    case pairs of
        [] ->
            []

        ( _, line ) :: rest ->
            line :: rightPairs rest


wrongPairs : List ( Line, Plain ) -> List Line
wrongPairs pairs =
    case pairs of
        [] ->
            []

        ( line, plain ) :: rest ->
            if isLong pairs then
                plain :: wrongPairs rest

            else
                line :: wrongPairs rest



-- WHAT A CALL REQUIRES


strict : List Line -> Int
strict _ =
    0


rightCall : List Line -> Int
rightCall items =
    case items of
        [] ->
            0

        _ :: rest ->
            strict rest


wrongCall : List Line -> Int
wrongCall items =
    if isLong items then
        strict (empty :: items)

    else
        strict items



-- A CONDITION THAT CAN'T BE WORKED OUT


depth : Int -> List a -> Int
depth start items =
    case items of
        [] ->
            if start > 50 then
                start + 9223372036854775807

            else
                start

        _ :: rest ->
            depth (start + 1) rest


wrongCondition : List Line -> List Line
wrongCondition items =
    requires depth 0 items >= 0
    ensures List.all (\item -> item.count >= 1) result
    items
