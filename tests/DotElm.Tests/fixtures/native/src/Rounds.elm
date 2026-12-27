module Rounds exposing (main)

{-| Rounds of work for a whole list, with a line written after each. What one round makes refers to what the round
before made, so memory that was given back too soon shows in the lines.
-}

import Dict exposing (Dict)
import Task exposing (Task)
import Terminal


type Item
    = Item { size : Int, words : List String, places : Dict Int String, before : Maybe Item, next : Int -> Int }


main : Terminal.Command
main =
    -- After a task, because what comes before the first one is done before the program carries anything out.
    Terminal.arguments
        |> Task.andThen (\_ -> List.range 1 60 |> List.map start |> rounds 1)
        |> Terminal.command


start : Int -> Item
start n =
    Item { size = n, words = [], places = Dict.empty, before = Nothing, next = (+) n }


rounds : Int -> List Item -> Task String Int
rounds number items =
    if number > 30 then
        Task.succeed 0

    else
        let
            made =
                items |> List.map (after number)
        in
        Terminal.writeLine (made |> List.map said |> String.join " ")
            |> Task.andThen (\_ -> rounds (number + 1) made)


after : Int -> Item -> Item
after number (Item item) =
    let
        numbers =
            List.range item.size (item.size + 300)
    in
    Item
        { size = modBy 1000 (item.next (List.sum numbers))
        , words = String.fromInt number :: List.take 3 item.words
        , places = numbers |> List.map (\n -> ( modBy 5 n, String.fromInt (n + number) )) |> Dict.fromList
        , before = Just (Item { item | before = Maybe.map alone item.before })
        , next = \n -> n + item.size + List.length item.words
        }


alone : Item -> Item
alone (Item item) =
    Item { item | before = Nothing }


said : Item -> String
said (Item { size, words, places, before, next }) =
    let
        ofBefore part =
            case before of
                Just (Item item) ->
                    part item

                Nothing ->
                    "-"

        olderWords (Item item) =
            String.concat item.words
    in
    [ String.fromInt (next size)
    , String.concat words
    , Dict.values places |> String.concat
    , ofBefore (.places >> Dict.values >> String.concat)
    , ofBefore (.before >> Maybe.map olderWords >> Maybe.withDefault "-")
    ]
        |> String.join ","
