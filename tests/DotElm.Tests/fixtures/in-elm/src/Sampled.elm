module Sampled exposing (said)

{-| Says what many small uses of the language give. It is run on .NET and as C, and both must say the same.
-}

import Array exposing (Array)
import Bitwise
import Dict exposing (Dict)
import Parser exposing ((|.), (|=), Parser)
import Set


type Shape
    = Dot
    | Circle Int
    | Box Int Int
    | Named String Shape


type Wrapped a
    = Wrapped a


type Colour
    = Red
    | Green


type Tree a
    = Leaf
    | Node (Tree a) a (Tree a)


{-| A step of a request that says in its type which parts it has. No value has the type `known`.
-}
type Step known
    = Step (List String)


type Kept known
    = Kept { before : List String, next : { known | host : () } -> Int }


type alias Point =
    { x : Int, y : Int, name : String }


type Later
    = Later (Int -> Later) Int


said : Int -> String
said n =
    [ numbers n, floats n, texts n, letters n, lists n, shapes n, records n, functions n ]
        ++ [ matches n, orders n, equals n, dicts n, arrays n, written n, sorts n ]
        ++ [ phantoms n, givenFunctions n, parsed n, joinedSteps n, changedRecords n, changedTrees n ]
        |> List.concat
        |> String.join "\n"


number : Int -> String
number =
    String.fromInt


bool : Bool -> String
bool isTrue =
    if isTrue then
        "yes"

    else
        "no"


numbers : Int -> List String
numbers n =
    [ n + 1, n - 9, n * n, n // 3, -n // 3, modBy 5 n, modBy 5 -n, modBy -5 n, negate n, abs -n, n // 0 ]
        ++ [ -9223372036854775808 ]
        ++ [ Bitwise.and n 12, Bitwise.shiftLeftBy 3 n, Bitwise.shiftRightBy 1 -n, Bitwise.shiftRightZfBy 28 -n ]
        |> List.map number


floats : Int -> List String
floats n =
    let
        half =
            toFloat n / 2
    in
    [ floor half, ceiling half, floor (half * 1.5e2), floor -half, floor (3 + half), round (sum [ half, 0.25 ]) ]
        ++ [ round -2.5, round half, truncate -half, truncate (sqrt 17) ]
        ++ [ Bitwise.or n 8, Bitwise.xor n 2, Bitwise.complement n ]
        |> List.map number


sum : List number -> number
sum items =
    List.foldl (+) 0 items


texts : Int -> List String
texts n =
    [ "é€𝄞" ++ number n
    , String.slice 1 -1 "abcdef"
    , String.slice -2 9 "abcdef"
    , String.fromList (List.reverse (String.toList "ab𝄞c"))
    , String.join ", " (String.split "-" "a-b--c")
    , String.join "|" (String.words "  two  words ")
    , number (List.length (String.words "") + List.length (String.words "  ") + List.length (String.words " a"))
    , number (List.length (String.lines "") + List.length (String.split "," ""))
    , String.trim "  \n x y \t"
    , String.join "|" (String.lines "a\nb\n")
    , number (String.length "𝄞")
    , bool (String.any Char.isDigit "ab3")
    , bool (String.all Char.isDigit "3a")
    , bool (String.contains "cd" "abcd")
    , bool (String.startsWith "ab" "abcd")
    , bool (String.endsWith "cd" "abcd")
    , String.map Char.toLower "ABZ[a"
    , String.join "," (List.map number (String.indexes "a" "banana"))
    , String.filter Char.isAlpha "a1b2" ++ String.trimLeft "  x " ++ String.trimRight " y  "
    , String.replace "a" "oo" "banana"
    , number (Char.toCode '𝄞')
    , firstOf ""
    , firstOf "𝄞x"
    , "😀" ++ String.fromChar '😀'
    , String.join "|" (String.split "aa" "aaaba")
    , number (List.length (String.indexes "aa" "aaaa"))
    , bool (String.endsWith "abcd" "cd")
    , "0 -0 +7 -12 007 9223372036854775807 9223372036854775808"
        ++ " -9223372036854775808 -9223372036854775809 99999999999999999999 - + +-1 1a ٣ 1.0"
        |> String.words
        |> (::) ""
        |> List.map (String.toInt >> Maybe.map number >> Maybe.withDefault "none")
        |> String.join ","
    , String.join "|" (String.words "a  b")
    ]


{-| A place, a row and a column after each parser, or the places of what is wrong.
-}
parsed : Int -> List String
parsed n =
    let
        place parser =
            Parser.succeed (\( row, column ) offset -> [ row, column, offset ])
                |. parser
                |= Parser.getPosition
                |= Parser.getOffset

        shown parser text =
            case Parser.run parser text of
                Ok places ->
                    places |> List.map number |> String.join " "

                Err problems ->
                    problems
                        |> List.map (\{ row, col } -> number row ++ " " ++ number col)
                        |> String.join ", "
                        |> (++) "wrong: "

        withNumber text =
            Parser.run Parser.int text |> Result.map number |> Result.withDefault "none"

        inBase text =
            Parser.run
                (Parser.number
                    { int = Just number
                    , hex = Just number
                    , octal = Just number
                    , binary = Just number
                    , float = Nothing
                    }
                )
                text
                |> Result.withDefault "none"

        float text =
            Parser.run Parser.float text |> Result.map String.fromFloat |> Result.withDefault "none"
    in
    [ shown (place (Parser.token "😀\nab")) "😀\nab"
    , shown (place (Parser.token "ab")) "a"
    , shown (place (Parser.chompUntil "42")) ("Is\n é😀 42" ++ number n)
    , shown (place (Parser.chompUntil "no")) "a\n😀é b"
    , shown (place (Parser.chompUntilEndOr "no")) "a\n😀é b"
    , shown (place (Parser.chompWhile Char.isAlpha)) "ab1"
    , shown (place (Parser.chompWhile (always True))) "é😀\n😀"
    , shown (place (Parser.multiComment "{-" "-}" Parser.Nestable)) "{- a {- b\n -} -}"
    , "7 007 12a 9223372036854775807 9223372036854775808 1.5 1e3 x"
        |> String.words
        |> List.map withNumber
        |> String.join ","
    , "0x1F 0xff 0o17 0b101 0 0xg 0x8000000000000000" |> String.words |> List.map inBase |> String.join ","
    , "7 .5 1.5e-3 99999999999999999999.5 1e+ x" |> String.words |> List.map float |> String.join ","
    ]


firstOf : String -> String
firstOf text =
    case String.uncons text of
        Just ( first, rest ) ->
            rest ++ String.fromChar first

        Nothing ->
            "none"


lists : Int -> List String
lists n =
    let
        items =
            List.range 1 6

        shown =
            List.map number >> String.join " "
    in
    [ shown (List.map (\item -> item * n) items)
    , shown (List.filter (\item -> modBy 2 item == 0) items)
    , shown (List.foldr (::) [ n ] items)
    , shown (List.sortBy (\item -> modBy 3 item) items)
    , shown (List.sort [ 3, n, 1, 2, 1 ])
    , String.join " " (List.sortBy String.length [ "ccc", "a", "bb", "b", "" ])
    , shown (List.map2 (+) items [ 10, 20 ])
    , shown (List.concatMap (\item -> [ item, item ]) [ 1, 2 ])
    , shown (1 :: 2 :: items ++ [ 7 ])
    , number (List.length items)
    , shown (List.drop 4 items ++ List.take 2 items)
    , shown (counting 100000 [])
    ]


counting : Int -> List Int -> List Int
counting left found =
    if left == 0 then
        List.take 3 found

    else
        counting (left - 1) (left + List.length (List.take 1 found) :: found)


shape : Shape -> String
shape item =
    case item of
        Dot ->
            "dot"

        Circle 0 ->
            "point"

        Circle size ->
            "circle " ++ number size

        Box wide high ->
            if wide == high then
                "square " ++ number wide

            else
                "box " ++ number (wide * high)

        Named "it" _ ->
            "it"

        Named name ((Named _ _) as other) ->
            name ++ " > " ++ shape other

        Named name other ->
            name ++ " = " ++ shape other


shapes : Int -> List String
shapes n =
    [ Dot, Circle 0, Circle n, Box n n, Box n 2, Named "it" Dot, Named "a" (Named "b" (Circle 3)) ]
        |> List.map shape


records : Int -> List String
records n =
    let
        point =
            { y = n, x = 1, name = "p" }

        moved =
            { point | x = point.x + 1, name = point.name ++ "!" }
    in
    [ point, moved, { moved | y = 0 } ]
        |> List.map (\{ x, y, name } -> name ++ number x ++ "," ++ number (y + .x point))


functions : Int -> List String
functions n =
    let
        add a b =
            a + b * n

        twice change =
            change >> change

        loop left =
            if left <= 0 then
                add

            else
                \a -> loop (left - 1) (a + 1)

        next (Later step now) =
            step (now + 1)

        counted now =
            Later counted now

        nowOf (Later _ now) =
            now
    in
    [ late (n > 3) n, late (n < 3) n, swapped n 1 5, add 1 2, twice (add 1) 3, loop 3 1 2 ]
        ++ [ List.foldl (<|) 1 [ add 2, add 3 ], nowOf (next (next (counted n))) ]
        ++ List.map ((|>) 5) [ (+) 1, add 2, always 7, choose (n > 3) ]
        |> List.map number


{-| Only one side needs something done before its value is there.
-}
late : Bool -> Int -> Int
late isNow item =
    1
        + (if isNow then
            item

           else
            List.sum (List.map (choose (item > 1)) [ item ])
          )


{-| The new arguments use the old ones.
-}
swapped : Int -> Int -> Int -> Int
swapped left one other =
    if left == 0 then
        one * 10 + other

    else
        swapped (left - 1) other one


choose : Bool -> Int -> Int
choose isLarge =
    if isLarge then
        \n -> n + 100

    else
        negate


matches : Int -> List String
matches n =
    [ pair ( n, [ 1, 2 ] ), pair ( 7, [] ), pair ( 1, [ n ] ), pair ( 2, [ 2, 3, 4 ] ) ]
        ++ [ letter 'a', letter 'b', letter 'z', word "one", word "two", word "", unwrap (Wrapped "w") ]
        ++ [ both (Just 1) (Err "e"), both (Just 1) (Ok 2), both Nothing (Ok 3), both Nothing (Err "") ]
        ++ [ large 5.5, large 1, colour Red, colour Green ]


pair : ( Int, List Int ) -> String
pair both_ =
    case both_ of
        ( 1, [ one ] ) ->
            "one " ++ number one

        ( _, [] ) ->
            "none"

        ( 2, first :: _ :: rest ) ->
            number (first + List.length rest)

        ( _, _ ) ->
            "other " ++ number (Tuple.first both_)


letter : Char -> String
letter item =
    case item of
        'a' ->
            "first"

        'z' ->
            "last"

        _ ->
            "between"


word : String -> String
word item =
    case item of
        "one" ->
            "1"

        "two" ->
            "2"

        _ ->
            "?"


unwrap : Wrapped a -> a
unwrap (Wrapped item) =
    item


both : Maybe Int -> Result String Int -> String
both one other =
    case ( one, other ) of
        ( Just a, Ok b ) ->
            number (a + b)

        ( Just _, Err problem ) ->
            problem

        ( Nothing, Ok b ) ->
            number b

        _ ->
            "neither"


large : Float -> String
large size =
    bool (size > 1.5 && size /= 1 || size < 0)


colour : Colour -> String
colour item =
    case item of
        Red ->
            "red"

        Green ->
            "green"


orders : Int -> List String
orders n =
    [ order (compare n 5)
    , order (compare "b" "ab")
    , order (compare [ 1, 2 ] [ 1 ])
    , order (compare [ 1, 2 ] [ 1, 3 ])
    , order (compare ( 1, "a" ) ( 1, "a" ))
    , order (compare ( 1, 'b' ) ( 1, 'a' ))
    , order (compare 1.5 2)
    , bool (n < 5 || "a" >= "b")
    , bool ([ 1 ] < [ 2 ] && ( 2, 1 ) > ( 1, 2 ))
    , bool (max "a" "b" == "b" && min 1.5 n_ <= 1.5)
    ]


n_ : Float
n_ =
    2


order : Order -> String
order item =
    case item of
        LT ->
            "less"

        EQ ->
            "equal"

        GT ->
            "greater"


equals : Int -> List String
equals n =
    [ [ Dot, Circle n ] == [ Dot, Circle 5 ]
    , Box 1 n == Box 1 (n + 1)
    , Named "a" Dot /= Named "a" Dot
    , { x = 1, y = "a" } == { x = 1, y = String.fromList [ 'a' ] }
    , ( 1.5, () ) == ( 1.5, () )
    , ( Red, Just Green ) == ( Red, Nothing )
    , Dict.fromList [ ( 1, "a" ), ( 2, "b" ), ( 3, "c" ) ] == Dict.fromList [ ( 3, "c" ), ( 2, "b" ), ( 1, "a" ) ]
    , Set.fromList [ 1, 2, 3 ] == Set.fromList [ 3, 2, 2 ]
    , tree [ 2, 1 ] == tree [ 2, 1 ]
    , [] == List.drop 1 [ n ]
    , [ 1, n ] == [ 1 ]
    , Circle n == Named "" Dot
    , sameParts n == Err n
    , List.map wholeOf [ n, 0 ] == [ Just ( n, "x" ), Nothing ]
    , List.head (String.toList (String.dropLeft n "ab")) == Nothing
    , Dict.fromList (pairsOf (List.range 1 9)) == Dict.fromList (pairsOf (List.reverse (List.range 1 9)))
    ]
        |> List.map bool


sameParts : Int -> Result Int Int
sameParts =
    Ok


{-| Gives what it has just made, and not only parts of it.
-}
wholeOf : Int -> Maybe ( Int, String )
wholeOf n =
    case ( n, "x" ) of
        ( 0, _ ) ->
            Nothing

        whole ->
            Just whole


pairsOf : List Int -> List ( Int, Int )
pairsOf =
    List.map (\item -> ( item, item ))


tree : List comparable -> Tree comparable
tree items =
    items |> List.foldl insert Leaf


insert : comparable -> Tree comparable -> Tree comparable
insert item into =
    case into of
        Leaf ->
            Node Leaf item Leaf

        Node left here right ->
            if item < here then
                Node (insert item left) here right

            else
                Node left here (insert item right)


dicts : Int -> List String
dicts n =
    let
        counts =
            List.range 1 200 |> List.foldl (\item -> Dict.update (modBy 17 (item * n)) (count item)) Dict.empty

        count item before =
            Just (item + Maybe.withDefault 0 before)
    in
    [ counts |> Dict.toList |> List.map (\( key, item ) -> number key ++ ":" ++ number item) |> String.join " "
    , counts |> Dict.remove 3 |> Dict.filter (\key _ -> key < 6) |> Dict.keys |> List.map number |> String.join " "
    , named |> Dict.get "two" |> Maybe.map number |> Maybe.withDefault "none"
    , Set.toList (Set.union (Set.fromList [ "b", "a" ]) (Set.fromList [ "c", "a" ])) |> String.concat
    ]


named : Dict String Int
named =
    Dict.fromList [ ( "one", 1 ), ( "two", 2 ) ]


arrays : Int -> List String
arrays n =
    let
        many =
            Array.initialize 1100 (\index -> index * n)

        shown : Array Int -> String
        shown items =
            Array.toList items |> List.map number |> String.join ","
    in
    [ shown (Array.slice 30 36 many)
    , shown (Array.slice -3 -1 many)
    , many |> Array.set 1050 5 |> Array.set 3 -1 |> Array.set 9999 0 |> Array.foldl (+) 0 |> number
    , many |> Array.foldr (\item total -> modBy 1000 (total * 3 + item)) 1 |> number
    , Array.append (Array.fromList [ 1, 2 ]) (Array.slice 0 40 many) |> Array.push 7 |> shown
    , Array.append many many |> Array.length |> number
    , many |> Array.map (\item -> item + 1) |> Array.get 1099 |> Maybe.map number |> Maybe.withDefault "none"
    , many
        |> Array.indexedMap (\index item -> item - index)
        |> Array.get 1033
        |> Maybe.map number
        |> Maybe.withDefault "none"
    , bool (Array.get 1100 many == Nothing && Array.isEmpty Array.empty && many == Array.map identity many)
    , shown (Array.repeat 3 n)
    ]


written : Int -> List String
written n =
    let
        part =
            toFloat n
    in
    [ 0, -0.0, 1, -1.5, 0.1, 1 / 3, 1.0e21, 1.2345678901234568e20, 1.0e22 ]
        ++ [ 1.0e-6, 1.0e-7, -1.234e-7, 5.0e-324, 1.7976931348623157e308 ]
        ++ [ 1 / 0, -1 / 0, 0 / 0, part / 7, 100, 12345.678, 4.35, 0.000123, 2 ^ 0.5, 1 ^ (1 / 0), 9007199254740993 ]
        ++ [ cos part, sin part, tan part, acos 0.3, asin 0.3, atan part, atan2 part -2, e, pi ]
        |> List.map String.fromFloat
        |> (++)
            [ number (3 ^ n)
            , number (0 ^ 0)
            , number (remainderBy 5 -n)
            , number (remainderBy -5 n)
            , String.reverse "a𝄞b"
            ]
        |> (++)
            (List.map shownFloat
                [ "1"
                , "-1.5e3"
                , ".5"
                , "5."
                , ""
                , "."
                , "e5"
                , "1e"
                , "1e+2"
                , "+3"
                , "--1"
                , " 1"
                , "1 "
                , "0x10"
                , "Infinity"
                , "-Infinity"
                , "NaN"
                , "1e999"
                , "1é"
                , "1.2.3"
                , "00012"
                ]
            )


shownFloat : String -> String
shownFloat text =
    text ++ "=" ++ (String.toFloat text |> Maybe.map String.fromFloat |> Maybe.withDefault "none")


sorts : Int -> List String
sorts n =
    let
        items =
            List.range 1 20 |> List.map (\index -> modBy 11 (index * n))

        shown =
            List.map number >> String.join ","
    in
    [ List.sortWith (\a b -> compare (modBy 4 b) (modBy 4 a)) items |> shown
    , List.sortWith (\_ _ -> LT) items |> shown
    , List.map3 (\a b c -> a + b * c) items [ 1, 2, 3 ] items |> shown
    , List.map4 (\a b c d -> a + b * c - d) items [ 1, 2, 3 ] items [ 4, 5 ] |> shown
    , List.map5 (\a b c d z -> a + b * c - d * z) items [ 1, 2, 3 ] items [ 4, 5 ] items |> shown
    ]


{-| Functions that are known where they are given to another one, in every way that C treats them differently.
-}
givenFunctions : Int -> List String
givenFunctions n =
    let
        items =
            List.range 1 6

        add3 a b c =
            a * 100 + b * 10 + c

        withN =
            add3 n

        plus =
            \a b -> a + b + n

        chosen =
            if n > 3 then
                (+) 1

            else
                (*) 2
    in
    [ swapping ((+) n) ((*) 2) 5 1
    , passedOn 3 (\a -> a - n) 100
    , howMany (\a -> modBy 2 a == 0) items
    , List.foldl withN 1 items
    , List.foldl plus 0 items
    , List.foldr withN 1 [ 1, 2 ]
    , List.sum (List.map2 withN items [ 4, 5, 6 ])
    , List.sum (List.map chosen items)
    , applied add3 n 2 3
    , applied (\a -> add3 (a + n)) n 2 3
    , nested items n
    , again (\a -> a + n) (\a -> a * 2) 3 1
    , String.foldl (\sign total -> total * n + Char.toCode sign) 0 "aé"
    , Array.foldl (add3 1) 0 (Array.fromList items)
    , Array.foldr (add3 n) 0 (Array.fromList items)
    , Array.indexedMap (add3 n) (Array.fromList items) |> Array.foldl (+) 0
    , Array.map (add3 n 1) (Array.fromList items) |> Array.foldl (+) 0
    ]
        |> List.map number


{-| The loop gives its first function another value, so that nothing is known of it.
-}
swapping : (Int -> Int) -> (Int -> Int) -> Int -> Int -> Int
swapping one other count value =
    if count == 0 then
        value

    else
        swapping other one (count - 1) (one value)


passedOn : Int -> (Int -> Int) -> Int -> Int
passedOn depth change value =
    if depth == 0 then
        change value

    else
        passedOn (depth - 1) change (change value) + 1


howMany : (a -> Bool) -> List a -> Int
howMany isWanted items =
    items |> List.filter (\item -> isWanted item) |> List.length


{-| Given a function of one, two or three arguments, which then gives another.
-}
applied : (Int -> Int -> Int -> Int) -> Int -> Int -> Int -> Int
applied function a b c =
    function a b c + function b c a


nested : List Int -> Int -> Int
nested items n =
    items
        |> List.map (\a -> items |> List.map (\b -> a * b + n) |> List.foldl (\c total -> total + c * a) 0)
        |> List.sum


again : (Int -> Int) -> (Int -> Int) -> Int -> Int -> Int
again one other count value =
    if count == 0 then
        one value

    else if modBy 2 count == 0 then
        again one one (count - 1) (other value)

    else
        again one other (count - 1) (one (other value))


{-| Several functions of `List` in a row, which become one loop, and those next to them that must not.
-}
joinedSteps : Int -> List String
joinedSteps n =
    let
        upTo limit =
            List.range 1 limit

        shift by amount =
            amount + by

        usedOnce =
            List.map (shift (n * 3)) (upTo 5)

        usedTwice =
            List.filter (\a -> modBy 3 a /= 0) (List.range -n n)

        usedInside =
            List.map (shift 1) (List.range 1 3)

        places =
            List.range 1 4 |> List.map (\a -> { x = a, y = a * n, name = number a })
    in
    [ List.range 1 10 |> List.map (shift n) |> List.filter (\a -> modBy 2 a == 0) |> List.sum
    , List.range 5 1 |> List.map (shift n) |> List.sum
    , List.range 5 5 |> List.product
    , List.range -3 3 |> List.foldl (\a before -> before * 2 - a) n
    , List.sum usedOnce
    , List.sum usedTwice * List.length usedTwice
    , List.range 1 3 |> List.map (\a -> a * List.sum usedInside) |> List.sum
    , places |> List.map .y |> List.sum
    , places |> List.filter (\place -> place.x > 2) |> List.length
    , List.range 1 6 |> List.filter (\a -> a > 2) |> List.filter (\a -> a < 6) |> List.map (\a -> a * a) |> List.product
    , List.range 1 3 |> List.map Circle |> List.map shapeSize |> List.foldl (-) 0
    , List.range 1 3 |> List.map shift |> List.foldl (\change value -> change value * 2) n
    , List.range 1 3 |> List.map (\a -> List.range 1 a |> List.map (shift a) |> List.sum) |> List.sum
    , List.range 9223372036854775806 9223372036854775807 |> List.map (\a -> a // 1000) |> List.length
    ]
        |> List.map number
        |> (++) [ List.range 1 4 |> List.map toFloat |> List.map (\a -> a / 8) |> List.sum |> String.fromFloat ]
        |> (++) (List.range 1 3 |> List.map number |> List.foldl (\a before -> a :: a :: before) [])


shapeSize : Shape -> Int
shapeSize sized =
    case sized of
        Circle across ->
            across

        _ ->
            0


type alias Tally =
    { one : Int, two : Int, seen : List Int }


{-| Records that are changed where nobody sees the old one, and where somebody still does.
-}
changedRecords : Int -> List String
changedRecords n =
    let
        fresh =
            { one = n, two = 2, seen = [] }

        shared =
            { one = n, two = 7, seen = [ n ] }

        twice =
            ( tallied 3 shared, tallied 4 shared )
    in
    [ tallied 5 fresh
    , Tuple.first twice
    , Tuple.second twice
    , shared
    , exchanged 3 { one = 1, two = n, seen = [] }
    , bothWays { one = 1, two = n, seen = [] }
    , remembering 3 { one = n, two = 0, seen = [] } []
    , inFunction { one = n, two = 1, seen = [] }
    , sometimesOld 4 shared { one = 0, two = 0, seen = [] }
    , aliased { one = n, two = 1, seen = [] }
    , chosenOne (n > 3) { one = n, two = 1, seen = [] }
    , inPair { one = n, two = 1, seen = [] }
    , inList { one = n, two = 1, seen = [] }
    , inStoredFunction { one = n, two = 1, seen = [] }
    , passedOnLater { one = n, two = 1, seen = [] }
    , { one = steps 3 { place = n, before = Start }, two = 0, seen = [] }
    ]
        |> List.map (\tally -> [ tally.one, tally.two, List.sum tally.seen, List.length tally.seen ])
        |> List.map (List.map number >> String.join ",")


tallied : Int -> Tally -> Tally
tallied count tally =
    if count == 0 then
        tally

    else
        tallied (count - 1) { tally | one = tally.one + count, seen = count :: tally.seen }


{-| Each new part needs the old value of the other one.
-}
exchanged : Int -> Tally -> Tally
exchanged count tally =
    if count == 0 then
        tally

    else
        exchanged (count - 1) { tally | one = tally.two, two = tally.one }


{-| Two changes of the same record in one expression.
-}
bothWays : Tally -> Tally
bothWays tally =
    added { tally | one = tally.one + 10 } { tally | two = tally.two + 10 }


added : Tally -> Tally -> Tally
added left right =
    { left | one = left.one * 100 + right.one, two = left.two * 100 + right.two }


{-| Every one is kept in a list before the next change.
-}
remembering : Int -> Tally -> List Tally -> Tally
remembering count tally old =
    if count == 0 then
        { tally | two = old |> List.map .one |> List.foldl (\one before -> before * 10 + one) 0 }

    else
        remembering (count - 1) { tally | one = tally.one + 1 } (tally :: old)


{-| A function has the old one.
-}
inFunction : Tally -> Tally
inFunction tally =
    let
        old =
            \by -> tally.one * by

        next =
            tallied 2 { tally | one = 50 }
    in
    { next | two = [ 1, 2 ] |> List.map old |> List.sum }


{-| A loop that goes on with a record of somebody else in one of its rounds.
-}
sometimesOld : Int -> Tally -> Tally -> Tally
sometimesOld count other tally =
    if count == 0 then
        { tally | two = tally.two + other.one }

    else if count == 2 then
        sometimesOld (count - 1) other other

    else
        sometimesOld (count - 1) other { tally | one = tally.one + count }


aliased : Tally -> Tally
aliased tally =
    let
        same =
            tally

        next =
            { same | one = same.one + 1 }
    in
    { next | two = tally.one * 100 + next.one }


chosenOne : Bool -> Tally -> Tally
chosenOne isFirst tally =
    let
        other =
            { tally | two = 9 }

        chosen =
            if isFirst then
                tally

            else
                other

        next =
            { chosen | one = 77 }
    in
    { next | two = tally.one + other.two * 10 }


inPair : Tally -> Tally
inPair tally =
    let
        oldAndNew =
            ( tally, { tally | one = tally.one + 5 } )
    in
    { tally | one = (Tuple.first oldAndNew).one * 1000 + (Tuple.second oldAndNew).one }


{-| The old one is in a list by the time it is changed, and read after that.
-}
inList : Tally -> Tally
inList tally =
    let
        old =
            [ tally, tally ]

        next =
            { tally | one = 90 }
    in
    { next | two = next.one * 1000 + (old |> List.map .one |> List.sum) }


{-| The same with a function that reads it.
-}
inStoredFunction : Tally -> Tally
inStoredFunction tally =
    let
        old =
            [ \by -> tally.one * by, \by -> tally.one + by ]

        next =
            { tally | one = 90 }
    in
    { next | two = next.one * 1000 + (old |> List.map (\function -> function 3) |> List.sum) }


{-| The old one is in a list when another function gets it to change.
-}
passedOnLater : Tally -> Tally
passedOnLater tally =
    let
        old =
            [ tally, tally ]

        next =
            tallied 2 tally
    in
    { next | two = next.one * 1000 + (old |> List.map .one |> List.sum) }


type alias Walk =
    { place : Int, before : Before }


type Before
    = Start
    | Before Walk


{-| The new one has the old one in it.
-}
steps : Int -> Walk -> Int
steps count walk =
    if count == 0 then
        placesOf 5 walk 0

    else
        steps (count - 1) { walk | place = walk.place + 1, before = Before walk }


placesOf : Int -> Walk -> Int -> Int
placesOf most walk found =
    case walk.before of
        Before old ->
            if most == 0 then
                -1

            else
                placesOf (most - 1) old (found * 100 + walk.place)

        Start ->
            found * 100 + walk.place


type Plant
    = Ground
    | Fork Plant Int Plant


planted : Int -> Plant -> Plant
planted value plant =
    case plant of
        Ground ->
            Fork Ground value Ground

        Fork left here right ->
            if value < here then
                Fork (planted value left) here right

            else if value > here then
                Fork left here (planted value right)

            else
                Fork left (here + 1000) right


grown : Int -> Plant -> Plant
grown count plant =
    if count == 0 then
        plant

    else
        grown (count - 1) (planted (modBy 17 (count * 7)) plant)


inOrder : Plant -> List Int
inOrder plant =
    case plant of
        Ground ->
            []

        Fork left here right ->
            inOrder left ++ here :: inOrder right


{-| Trees and dictionaries that are changed while an older one, or a part of one, can still be seen.
-}
changedTrees : Int -> List String
changedTrees n =
    let
        shared =
            grown 9 (Fork Ground n Ground)

        twice =
            ( grown 3 shared, grown 5 shared )

        filled =
            List.foldl (\key -> Dict.insert (modBy 11 (key * 7)) key) Dict.empty (List.range 0 n)

        more =
            List.foldl (\key -> Dict.insert (key * 3) -key) filled (List.range 0 n)

        fewer =
            List.foldl Dict.remove more [ 3, 6, 0, 100 ]
    in
    [ inOrder (grown 20 Ground)
    , inOrder shared
    , inOrder (Tuple.first twice)
    , inOrder (Tuple.second twice)
    , twins (grown 6 Ground)
    , wholeAndPart (grown 9 Ground)
    , partThenWhole (grown 9 Ground)
    , everyOne 4 (grown 3 Ground) []
    , treeInFunction (grown 5 Ground)
    , sometimesOldTree 5 shared (grown 2 Ground)
    , namedTwice (grown 9 Ground)
    , turned (grown 9 Ground)
    , oneFromIts (grown 9 Ground)
    , inOrder (grown 9 (Fork shared (n + 500) Ground))
    , inOrder (grown 4 (writtenDown n))
    , inOrder (grown 6 (writtenDown n))
    , inOrder shared
    , Dict.keys filled ++ Dict.values filled
    , Dict.keys more ++ Dict.values more
    , Dict.keys fewer ++ Dict.values fewer
    , dictsInDict n
    , List.range 0 n |> List.foldl Set.insert (Set.fromList [ 50, 3 ]) |> Set.toList
    ]
        |> List.map (List.map number >> String.join ",")


{-| Both sides are the same plant.
-}
twins : Plant -> List Int
twins plant =
    case Fork plant 100 plant of
        Fork left _ right ->
            inOrder (grown 4 left) ++ inOrder right

        Ground ->
            []


wholeAndPart : Plant -> List Int
wholeAndPart plant =
    case plant of
        Fork left here _ ->
            let
                changed =
                    grown 4 plant
            in
            inOrder left ++ here :: inOrder changed

        Ground ->
            []


partThenWhole : Plant -> List Int
partThenWhole plant =
    case plant of
        Fork _ _ right ->
            let
                changed =
                    grown 12 right
            in
            inOrder changed ++ inOrder plant

        Ground ->
            []


everyOne : Int -> Plant -> List Plant -> List Int
everyOne count plant old =
    if count == 0 then
        List.concatMap inOrder (plant :: old)

    else
        everyOne (count - 1) (planted (count * 5) plant) (plant :: old)


treeInFunction : Plant -> List Int
treeInFunction plant =
    let
        old =
            \by -> List.map ((*) by) (inOrder plant)

        next =
            grown 12 plant
    in
    inOrder next ++ old 2


sometimesOldTree : Int -> Plant -> Plant -> List Int
sometimesOldTree count other plant =
    if count == 0 then
        inOrder plant ++ inOrder other

    else if count == 2 then
        sometimesOldTree (count - 1) other other

    else
        sometimesOldTree (count - 1) other (planted (count * 2) plant)


{-| The whole and its parts have names in one pattern.
-}
namedTwice : Plant -> List Int
namedTwice plant =
    case plant of
        Fork ((Fork inner here _) as left) _ right ->
            inOrder (Fork (grown 3 inner) (here + 1) (grown 2 right)) ++ inOrder left

        _ ->
            []


{-| New nodes from the parts of old ones, in another order.
-}
turned : Plant -> List Int
turned plant =
    case plant of
        Fork (Fork a first b) second c ->
            inOrder (Fork a first (Fork b second c)) ++ inOrder (Fork c first (Fork b second a))

        Fork a second (Fork b third c) ->
            inOrder (Fork (Fork a second b) third c)

        other ->
            inOrder other


{-| The values are dictionaries, which a change of the outer one doesn't make its own.
-}
dictsInDict : Int -> List Int
dictsInDict n =
    let
        inner =
            Dict.fromList [ ( 1, n ), ( 2, 20 ) ]

        outer =
            Dict.fromList [ ( 1, inner ), ( 2, inner ), ( 3, Dict.empty ) ]

        changed =
            outer |> Dict.map (\key -> Dict.insert key 99) |> Dict.update 2 (Maybe.map (Dict.insert 7 7))
    in
    List.concatMap Dict.values (inner :: Dict.values outer ++ Dict.values changed)


{-| A new node with nothing from the old one but a number.
-}
oneFromIts : Plant -> List Int
oneFromIts plant =
    case plant of
        Fork _ here _ ->
            let
                other =
                    Fork Ground (here + 1) (Fork Ground (here + 2) Ground)
            in
            inOrder other ++ inOrder plant

        Ground ->
            []


{-| A tree that is all written in the code, so it is made once.
-}
writtenDown : Int -> Plant
writtenDown n =
    if n > 1000 then
        Ground

    else
        Fork (Fork Ground 3 Ground) 8 (Fork Ground 12 Ground)


{-| Every character there is, in one number for each thing that is asked of it.
-}
letters : Int -> List String
letters n =
    [ number (summed (Char.toUpper >> Char.toCode) 0 0)
    , number (summed (Char.toLower >> Char.toCode) 0 0)
    , number (summed (String.fromChar >> String.toUpper >> codes) 0 0)
    , number (summed (String.fromChar >> String.toLower >> codes) 0 0)
    , number (summed (\one -> String.toLower ("aΣ" ++ String.fromChar one ++ "b") |> codes) 0 0)
    , number (summed (\one -> String.toLower (String.fromChar one ++ "Σ") |> codes) 0 0)
    , String.toUpper "straße ﬁ é 𐐨 ıi" ++ String.toLower "ΟΔΟΣ Σ ΟΣΑ İ É 𐐀 ΑΣ."
    , String.toUpper (String.dropLeft 1 "😀a") ++ String.toLower (String.left 1 "😀" ++ "Σ") |> codes |> number
    , String.toUpper "" ++ String.toLower "" ++ number n
    , [ "a\u{000D}\nb\u{000D}c\n", "\u{000D}\u{000D}\n", "a\n\u{000D}b\u{000D}", "" ]
        |> List.map (String.lines >> String.join "|")
        |> String.join ","
    , List.range 0 70000
        |> List.map (Char.fromCode >> String.fromChar)
        |> List.filter (\one -> String.trim one == "" || String.words one == [ "" ])
        |> String.concat
        |> codes
        |> number
    , [ 'a', '\u{D7FF}', '\u{E000}', '\u{FFFF}', '😀', '\u{10FFFF}' ]
        |> List.sort
        |> List.map (Char.toCode >> number)
        |> String.join ","
    , [ '😀' < '\u{E000}', '😀' > '\u{D7FF}', '😀' >= '\u{E000}', min '😀' '\u{E000}' == '😀', "😀" < "\u{E000}" ]
        |> List.map bool
        |> String.join ","
    , unordered (0 / toFloat (n - n))
    ]


{-| What is no number has no place among the others.
-}
unordered : Float -> String
unordered none =
    [ none < 1, none > 1, 1 > none, none >= 1, 1 >= none, none <= 1, none <= none, none == none ]
        ++ [ min none 1 == 1, max none 1 == 1 ]
        ++ [ compare none 1 == GT, compare 1 none == GT, compare ( none, 1 ) ( 1, 1 ) == GT, compare 1 1.5 == LT ]
        |> List.map bool
        |> String.join ","


summed : (Char -> Int) -> Int -> Int -> Int
summed ask code total =
    if code > 0x00110000 then
        total

    else
        summed ask (code + 1) (modBy 1000000007 (total * 31 + ask (Char.fromCode code)))


codes : String -> Int
codes text =
    String.foldl (\unit total -> modBy 1000000007 (total * 31 + Char.toCode unit)) (String.length text) text


phantoms : Int -> List String
phantoms n =
    let
        (Step plain) =
            sameStep (Step [ number n ])

        (Step typed) =
            sameStep (Step [ "any type" ] |> asInt)

        (Kept { before }) =
            sameAgain (Kept { before = [ "kept" ], next = \_ -> 1 })
    in
    plain ++ typed ++ before


withHost : Step known -> Step { known | host : () }
withHost (Step parts) =
    Step ("host" :: parts)


withoutHost : Step { known | host : () } -> Step known
withoutHost (Step parts) =
    Step (List.reverse parts)


{-| Its type says nothing of a record, though what it goes through extends `known`.
-}
sameStep : Step known -> Step known
sameStep step =
    step |> withHost |> withoutHost


asInt : Step Int -> Step Int
asInt step =
    step


sameAgain : Kept known -> Kept known
sameAgain (Kept data) =
    Kept data
