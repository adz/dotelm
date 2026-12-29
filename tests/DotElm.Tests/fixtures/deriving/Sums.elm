module Sums exposing (main)

import Char
import Dict
import Set


type Shape
    = Circle Float
    | Box { width : Int, height : Int }
    | Many (List Shape)


shown : Shape -> String
shown shape =
    case shape of
        Circle radius ->
            $"circle {String.fromFloat (radius * 2)}"

        Box { width, height } ->
            $"box {width * height}"

        Many shapes ->
            shapes |> List.map shown |> String.join "+"


isEven : Int -> Bool
isEven number =
    let
        even n =
            if n == 0 then
                True

            else
                odd (n - 1)

        odd n =
            if n == 0 then
                False

            else
                even (n - 1)
    in
    even number


yes : Bool -> String
yes truth =
    if truth then
        "yes"

    else
        "no"


whole : Maybe Int -> String
whole found =
    found |> Maybe.map String.fromInt |> Maybe.withDefault "none"


type alias Person =
    { name : String, age : Int }


older : Person -> Person
older person =
    { person | age = person.age + 1 }


order : Order -> String
order found =
    case found of
        LT ->
            "LT"

        EQ ->
            "EQ"

        GT ->
            "GT"


main : String
main =
    [ shown (Many [ Circle 1.25, Box { width = 3, height = 4 }, Many [] ])
    , yes (isEven 101) ++ yes (isEven 100)
    , older { name = "Ann", age = 41 } |> (\{ name, age } -> $"{name} {age}")
    , "one, two,three" |> String.split "," |> List.map String.trim |> List.sort |> String.join "/"
    , String.toInt "12" |> whole
    , String.toInt "1x" |> whole
    , List.range 1 10 |> List.filter (modBy 3 >> (==) 0) |> List.map String.fromInt |> String.concat
    , List.foldr (\one all -> all * 10 + one) 0 [ 1, 2, 3 ] |> String.fromInt
    , [ ( 2, "b" ), ( 1, "z" ), ( 2, "a" ) ] |> List.sort |> List.map Tuple.second |> String.concat
    , [ "ccc", "a", "bb", "d" ] |> List.sortBy String.length |> String.concat
    , [ 3, 1, 2 ] |> List.sortWith (\a b -> compare b a) |> List.map String.fromInt |> String.concat
    , Dict.fromList [ ( "k", 1 ), ( "a", 2 ) ]
        |> Dict.insert "m" 7
        |> Dict.remove "k"
        |> Dict.toList
        |> List.map (\( key, n ) -> $"{key}{n}")
        |> String.concat
    , Set.fromList [ 5, 1, 5 ] |> Set.toList |> List.map String.fromInt |> String.join " "
    , [ compare 1 2, compare "b" "a", compare ( 1, 'c' ) ( 1, 'c' ), compare [ 1 ] [ 1, 2 ] ]
        |> List.map order
        |> String.concat
    , "Hällo wörld" |> String.words |> List.map String.reverse |> String.join "."
    , String.toUpper "straße" ++ String.map Char.toUpper "abc" ++ String.filter Char.isDigit "a1b2"
    , String.slice 1 -1 "abcd" ++ String.left 2 "xyz" ++ String.right 1 "xyz" ++ String.dropLeft 1 "pq"
    , String.uncons "q!" |> Maybe.map (\( first, rest ) -> rest ++ String.fromChar first) |> Maybe.withDefault ""
    , String.padLeft 5 '0' "42" ++ String.repeat 3 "ab"
    , String.fromInt (-7 // 2)
        ++ String.fromInt (modBy 4 -7)
        ++ String.fromInt (remainderBy 4 -7)
        ++ String.fromInt (round 2.5)
        ++ String.fromInt (floor -0.5)
    , String.fromFloat (7 / 2) ++ " " ++ String.fromFloat (toFloat 3)
    , [ Just 1, Nothing, Just 3 ] |> List.filterMap identity |> List.sum |> String.fromInt
    , List.map2 (\a b -> a ++ b) [ "1", "2" ] [ "x", "y", "z" ] |> String.concat
    , yes ({ a = 1, b = [ "x" ] } == { b = [ "x" ], a = 1 }) ++ yes (Just 'a' /= Just 'b')
    , (List.head [ 'x' ] |> Maybe.map String.fromChar |> Maybe.withDefault "") ++ yes (List.member 3 [ 1, 2 ])
    , Result.map ((+) 1) (Ok 2) |> Result.withDefault 0 |> String.fromInt
    , String.lines "a\nb\n\nc" |> List.length |> String.fromInt
    , yes (String.contains "nd" "land")
        ++ yes (String.startsWith "la" "land")
        ++ (String.indexes "a" "banana" |> List.map String.fromInt |> String.concat)
    , List.concatMap (\n -> [ n, n * n ]) [ 2, 3 ] |> List.reverse |> List.map String.fromInt |> String.join ","
    , List.partition (\n -> n > 1) [ 1, 2, 3 ] |> Tuple.first |> List.length |> String.fromInt
    , String.foldl (\letter n -> n * 31 + Char.toCode letter) 7 "ab" |> String.fromInt
    , [ 1, 2, 3 ] |> List.indexedMap Tuple.pair |> List.map (\( i, n ) -> i * n) |> List.maximum |> whole
    , List.range 1 20000 |> List.foldl (+) 0 |> String.fromInt
    , List.range 1 5000 |> List.map ((*) 2) |> List.length |> String.fromInt
    , List.repeat 3000 "x" |> String.concat |> String.length |> String.fromInt
    ]
        |> String.join "\n"
