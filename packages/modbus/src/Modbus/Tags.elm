module Modbus.Tags exposing
    ( Input(..)
    , Kind(..)
    , Output(..)
    , Place
    , Request
    , Setting
    , Values
    , both
    , input
    , output
    , parts
    , requests
    , set
    , twice
    , value
    , valuesFrom
    )

{-| Names for addresses, and which requests they need. Nothing here talks to a device.
-}

import Dict exposing (Dict)


type Kind
    = Coil
    | Switch
    | Register
    | InputRegister


type alias Place =
    { kind : Kind, address : Int, name : String }


{-| What was read, by kind and address. A bit is 0 or 1.
-}
type alias Values =
    Dict ( Int, Int ) Int


type Input a
    = Input (List Place) (Values -> Maybe a)


type Output a
    = Output Place (a -> Int) (Int -> a)


type alias Setting =
    { place : Place, value : Int }


{-| Neighbours of one kind, which travel together.
-}
type alias Request =
    { kind : Kind, address : Int, values : List Setting }


input : Kind -> (Int -> a) -> String -> Int -> Input a
input kind meaning name address =
    let
        place =
            { kind = kind, address = address, name = name }
    in
    Input [ place ] (Dict.get (key place) >> Maybe.map meaning)


output : Kind -> (a -> Int) -> (Int -> a) -> String -> Int -> Output a
output kind toWord fromWord name address =
    Output { kind = kind, address = address, name = name } toWord fromWord


set : a -> Output a -> Setting
set wanted (Output place toWord _) =
    { place = place, value = toWord wanted }


both : (a -> b -> c) -> Input a -> Input b -> Input c
both combine (Input places first) (Input others second) =
    Input (places ++ others) (\values -> Maybe.map2 combine (first values) (second values))


value : Values -> Input a -> Maybe a
value values (Input _ meaning) =
    meaning values


{-| The requests that read all places, as few as there can be. A place that two names have is asked for once.
-}
requests : List Place -> List Request
requests places =
    places |> List.map (\place -> { place = place, value = 0 }) |> parts


{-| The settings in the order of their kinds and addresses, those that are neighbours together.
-}
parts : List Setting -> List Request
parts settings =
    settings |> List.sortBy (.place >> key) |> List.foldr joined []


{-| Places come from the last to the first, so each goes in front of the request that begins behind it.
-}
joined : Setting -> List Request -> List Request
joined setting later =
    let
        alone =
            { kind = setting.place.kind, address = setting.place.address, values = [ setting ] }
    in
    case later of
        next :: rest ->
            if next.kind /= alone.kind then
                alone :: later

            else if next.address == alone.address then
                later

            else if next.address == alone.address + 1 && List.length next.values < most alone.kind then
                { next | address = alone.address, values = setting :: next.values } :: rest

            else
                alone :: later

        [] ->
            [ alone ]


{-| Two settings for one address.
-}
twice : List Setting -> Maybe ( Place, Place )
twice settings =
    let
        places =
            settings |> List.map .place |> List.sortBy key
    in
    List.map2 Tuple.pair places (List.drop 1 places)
        |> List.filter (\( one, other ) -> key one == key other)
        |> List.head


valuesFrom : Request -> List Int -> Values
valuesFrom request words =
    words
        |> List.indexedMap (\index word -> ( ( number request.kind, request.address + index ), word ))
        |> Dict.fromList


{-| The most that one request can read or write.
-}
most : Kind -> Int
most kind =
    case kind of
        Coil ->
            1968

        Switch ->
            2000

        Register ->
            123

        InputRegister ->
            125


key : Place -> ( Int, Int )
key place =
    ( number place.kind, place.address )


number : Kind -> Int
number kind =
    case kind of
        Coil ->
            0

        Switch ->
            1

        Register ->
            2

        InputRegister ->
            3
