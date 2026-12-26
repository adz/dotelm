module Spread exposing (failing, logging, made)

{-| Lists with much work for each item. The first items take longest, so on several cores the last ones are done first.
-}

import Dict exposing (Dict)


type alias Made =
    { size : Int, words : List String, places : Dict Int (List Int), next : Int -> Maybe Int }


work : Int -> Made
work n =
    let
        numbers =
            List.range 1 (3000 - 10 * n)

        place one =
            Dict.update (modBy 7 one) (Maybe.withDefault [] >> (::) one >> List.take 3 >> Just)
    in
    { size = List.sum numbers
    , words = numbers |> List.filter (\one -> modBy 500 one == n) |> List.map String.fromInt
    , places = numbers |> List.foldl place Dict.empty
    , next = \step -> List.drop step numbers |> List.head
    }


said : Made -> String
said { size, words, places, next } =
    [ [ size ], Dict.values places |> List.concat, next 5 |> Maybe.map List.singleton |> Maybe.withDefault [] ]
        |> List.concat
        |> List.map String.fromInt
        |> List.append words
        |> String.join ","


{-| Also with a list of that kind for each item.
-}
made : Int -> String
made n =
    let
        inside item =
            List.range item (item + 3) |> List.map work
    in
    (List.range n 200 |> List.map work)
        ++ (List.range n 50 |> List.map inside |> List.concat)
        |> List.map said
        |> String.join "\n"


failing : Int -> String
failing n =
    let
        one item =
            if List.member item [ 60, 61, 190 ] then
                { size = 0
                , words = [ Debug.todo (String.fromInt (item + (work item).size * 0)) ]
                , places = Dict.empty
                , next = Just
                }

            else
                work item
    in
    List.range n 200 |> List.map one |> List.map said |> String.concat


logging : Int -> String
logging n =
    let
        one item =
            Debug.log "after" (item + (work (Debug.log "before" item)).size * 0)
    in
    List.range n 200 |> List.map one |> List.map String.fromInt |> String.concat
