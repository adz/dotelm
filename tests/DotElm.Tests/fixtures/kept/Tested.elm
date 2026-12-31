module Tested exposing (..)

{-| Rules that no solver knows anything about. They are proved where the code makes the very test, and nowhere else.
-}

import Dict exposing (Dict)


type alias Chosen =
    invariant { byName, chosen } -> Dict.member chosen byName
    { byName : Dict String Int, chosen : String }


type alias Name =
    invariant { text } -> String.trim text == text && String.length text > 0
    { text : String, size : Float }


type alias Ordered =
    invariant { items } -> List.sort items == items
    { items : List Int, other : List Int }


type alias Outside =
    invariant { items, wanted } -> not (List.member wanted items)
    { items : List Int, wanted : Int }


rightName : String -> Maybe Name
rightName text =
    if String.trim text == text && String.length text > 0 then
        Just { text = text, size = 0 }

    else
        Nothing


rightNested : String -> Maybe Name
rightNested text =
    if String.length text > 0 then
        if String.trim text == text then
            Just { text = text, size = 0 }

        else
            Nothing

    else
        Nothing


rightElse : String -> Maybe Name
rightElse text =
    if not (String.trim text == text) || not (String.length text > 0) then
        Nothing

    else
        Just { text = text, size = 0 }


isName : String -> Bool
isName text =
    String.trim text == text && String.length text > 0


rightHelper : String -> Maybe Name
rightHelper text =
    if isName text then
        Just { text = text, size = 0 }

    else
        Nothing


rightSame : Name -> Name
rightSame name =
    { name | size = name.size + 1 }


rightOrdered : List Int -> List Int -> Maybe Ordered
rightOrdered items other =
    if List.sort items == items then
        Just { items = items, other = other }

    else
        Nothing


rightOutside : Int -> List Int -> Maybe Outside
rightOutside wanted items =
    if List.member wanted items then
        Nothing

    else
        Just { items = items, wanted = wanted }


wrongHalf : String -> Maybe Name
wrongHalf text =
    if String.trim text == text then
        Just { text = text, size = 0 }

    else
        Nothing


wrongOr : String -> Maybe Name
wrongOr text =
    if String.trim text == text || String.length text > 0 then
        Just { text = text, size = 0 }

    else
        Nothing


wrongElse : String -> Maybe Name
wrongElse text =
    if String.trim text == text && String.length text > 0 then
        Nothing

    else
        Just { text = text, size = 0 }


wrongElseHalf : String -> Maybe Name
wrongElseHalf text =
    if not (String.trim text == text) && not (String.length text > 0) then
        Nothing

    else
        Just { text = text, size = 0 }


wrongText : String -> String -> Maybe Name
wrongText text other =
    if String.trim text == text && String.length text > 0 then
        Just { text = other, size = 0 }

    else
        Nothing


wrongChanged : String -> Maybe Name
wrongChanged text =
    if String.trim text == text && String.length text > 0 then
        Just { text = text ++ " ", size = 0 }

    else
        Nothing


wrongItems : List Int -> List Int -> Maybe Ordered
wrongItems items other =
    if List.sort items == items then
        Just { items = other, other = items }

    else
        Nothing


wrongBefore : List Int -> Maybe Ordered
wrongBefore items =
    if List.sort items == items then
        Just { items = 1 :: items, other = [] }

    else
        Nothing


wrongField : Ordered -> Ordered
wrongField ordered =
    { items = ordered.other, other = ordered.items }


wrongOutside : Int -> List Int -> Maybe Outside
wrongOutside wanted items =
    if List.member wanted items then
        Just { items = items, wanted = wanted }

    else
        Nothing


wrongWanted : Int -> List Int -> Maybe Outside
wrongWanted wanted items =
    if List.member wanted items then
        Nothing

    else
        Just { items = items, wanted = wanted + 1 }


wrongLambda : List (List Int) -> List (Maybe Ordered)
wrongLambda all =
    List.map2
        (\first second ->
            if List.sort first == first then
                Just { items = second, other = [] }

            else
                Nothing
        )
        all
        (List.map List.reverse all)


wrongPattern : ( List Int, List Int ) -> Maybe Ordered
wrongPattern pair =
    case pair of
        ( first, second ) ->
            if List.sort first == first then
                case ( second, first ) of
                    ( items, _ ) ->
                        Just { items = items, other = [] }

            else
                Nothing


wrongTail : List (List Int) -> Maybe Ordered
wrongTail all =
    case all of
        first :: second :: _ ->
            if List.sort first == first then
                Just { items = second, other = [] }

            else
                Nothing

        _ ->
            Nothing


rightTail : List (List Int) -> Maybe Ordered
rightTail all =
    case all of
        _ :: second :: _ ->
            if List.sort second == second then
                Just { items = second, other = [] }

            else
                Nothing

        _ ->
            Nothing


wrongAgain : Int -> List Int -> Maybe Ordered
wrongAgain times items =
    if List.sort items == items then
        if times > 0 then
            wrongAgain (times - 1) (List.reverse items)

        else
            Just { items = List.reverse items, other = items }

    else
        Nothing


type Holder
    = Left (List Int) (List Int)
    | Right (List Int) (List Int)


wrongHolder : Holder -> Maybe Ordered
wrongHolder holder =
    case holder of
        Left first second ->
            if List.sort first == first then
                Just { items = second, other = [] }

            else
                Nothing

        Right first second ->
            if List.sort second == second then
                Just { items = first, other = [] }

            else
                Nothing


wrongTwoHolders : Holder -> Holder -> Maybe Ordered
wrongTwoHolders one two =
    case one of
        Left first _ ->
            if List.sort first == first then
                case two of
                    Left other _ ->
                        Just { items = other, other = [] }

                    _ ->
                        Nothing

            else
                Nothing

        _ ->
            Nothing


rightChosen : Dict String Int -> String -> Maybe Chosen
rightChosen byName chosen =
    if Dict.member chosen byName then
        Just { byName = byName, chosen = chosen }

    else
        Nothing


wrongChosen : Dict String Int -> String -> Maybe Chosen
wrongChosen byName chosen =
    if Dict.member chosen byName then
        Just { byName = Dict.remove chosen byName, chosen = chosen }

    else
        Nothing
