module NativeText exposing
    ( chompBase10
    , consumeBase
    , consumeBase16
    , contains
    , endsWith
    , filter
    , findSubString
    , foldr
    , indexes
    , isAsciiCode
    , isSubChar
    , isSubString
    , lines
    , map
    , split
    , startsWith
    , toInt
    , trim
    , trimLeft
    , trimRight
    , uncons
    , words
    )

{-| Text functions in Elm, made of the few that are written in C: length, slice, append, cons, foldl and the character
at a place. Those for elm/parser are at the end. What they promise is said in `Parsing.cs`, which has the same ones.
There are only functions here: a value would be made after those of the program, which may need it.
-}


startsWith : String -> String -> Bool
startsWith part text =
    String.slice 0 (String.length part) text == part


contains : String -> String -> Bool
contains part text =
    find part text 0 >= 0


endsWith : String -> String -> Bool
endsWith part text =
    String.slice (String.length text - String.length part) (String.length text) text == part


{-| Where a text comes next, or -1.
-}
find : String -> String -> Int -> Int
find part text place =
    if place + String.length part > String.length text then
        -1

    else if String.slice place (place + String.length part) text == part then
        place

    else
        find part text (place + 1)


indexes : String -> String -> List Int
indexes part text =
    if String.length part == 0 then
        []

    else
        indexesFrom part text 0 []


indexesFrom : String -> String -> Int -> List Int -> List Int
indexesFrom part text place found =
    let
        next =
            find part text place
    in
    if next < 0 then
        List.reverse found

    else
        indexesFrom part text (next + String.length part) (next :: found)


split : String -> String -> List String
split part text =
    if String.length part == 0 then
        foldr (\c rest -> String.cons c "" :: rest) [] text

    else
        splitFrom part text 0 []


splitFrom : String -> String -> Int -> List String -> List String
splitFrom part text place found =
    let
        next =
            find part text place
    in
    if next < 0 then
        List.reverse (String.slice place (String.length text) text :: found)

    else
        splitFrom part text (next + String.length part) (String.slice place next text :: found)


foldr : (Char -> b -> b) -> b -> String -> b
foldr step state text =
    String.foldl (::) [] text |> List.foldl step state


{-| Digits with an optional sign. A number too large for an `Int` is not one.
-}
toInt : String -> Maybe Int
toInt text =
    let
        isNegative =
            startsWith "-" text

        digits =
            if isNegative || startsWith "+" text then
                String.dropLeft 1 text

            else
                text
    in
    if digits == "" then
        Nothing

    else
        String.foldl withDigit (Just 0) digits |> Maybe.andThen (signed isNegative)


{-| Counts below zero, because the smallest `Int` has no positive one.
-}
withDigit : Char -> Maybe Int -> Maybe Int
withDigit letter before =
    case before of
        Just below ->
            let
                digit =
                    Char.toCode letter - 48
            in
            if digit < 0 || digit > 9 || below < -922337203685477580 then
                Nothing

            else if below == -922337203685477580 && digit > 8 then
                Nothing

            else
                Just (below * 10 - digit)

        Nothing ->
            Nothing


signed : Bool -> Int -> Maybe Int
signed isNegative below =
    if isNegative then
        Just below

    else if below == -9223372036854775808 then
        Nothing

    else
        Just -below


uncons : String -> Maybe ( Char, String )
uncons text =
    case List.head (String.toList (String.dropLeft 0 text)) of
        Just first ->
            Just ( first, String.slice (String.length (String.cons first "")) (String.length text) text )

        Nothing ->
            Nothing


lines : String -> List String
lines text =
    if String.any ((==) '\u{000D}') text then
        withReturns (split "\n" text) []

    else
        split "\n" text


{-| Lines may end in a carriage return too, or in both. `found` has the last one first.
-}
withReturns : List String -> List String -> List String
withReturns parts found =
    case parts of
        [] ->
            List.reverse found

        [ last ] ->
            List.foldl (::) found (split "\u{000D}" last) |> List.reverse

        part :: rest ->
            let
                own =
                    if endsWith "\u{000D}" part then
                        String.dropRight 1 part

                    else
                        part
            in
            withReturns rest (List.foldl (::) found (split "\u{000D}" own))


{-| What JavaScript takes for a space, for a text of one unit.
-}
isSpace : String -> Bool
isSpace letter =
    if letter < "\u{00A0}" then
        letter == " " || (letter >= "\t" && letter <= "\u{000D}")

    else
        (letter >= "\u{2000}" && letter <= "\u{200A}")
            || contains letter
                "\u{00A0}\u{1680}\u{2028}\u{2029}\u{202F}\u{205F}\u{3000}\u{FEFF}"


map : (Char -> Char) -> String -> String
map change text =
    String.fromList (foldr (\letter rest -> change letter :: rest) [] text)


filter : (Char -> Bool) -> String -> String
filter isWanted text =
    let
        step letter rest =
            if isWanted letter then
                letter :: rest

            else
                rest
    in
    String.fromList (foldr step [] text)


trim : String -> String
trim text =
    trimLeft (trimRight text)


trimLeft : String -> String
trimLeft text =
    String.slice (firstOther 1 text 0) (String.length text) text


trimRight : String -> String
trimRight text =
    String.slice 0 (firstOther -1 text (String.length text - 1) + 1) text


{-| The first place from here on, going by `step`, that has no space.
-}
firstOther : Int -> String -> Int -> Int
firstOther step text place =
    if place >= 0 && place < String.length text && isSpace (String.slice place (place + 1) text) then
        firstOther step text (place + step)

    else
        place


words : String -> List String
words text =
    case wordsFrom text (String.length text) (String.length text - 1) [] of
        [] ->
            [ "" ]

        found ->
            found


{-| Reads backwards. `end` is where the word that `place` may be in ends.
-}
wordsFrom : String -> Int -> Int -> List String -> List String
wordsFrom text end place found =
    if place < 0 then
        if end > 0 then
            String.slice 0 end text :: found

        else
            found

    else if isSpace (String.slice place (place + 1) text) then
        wordsFrom text
            place
            (place - 1)
            (if end > place + 1 then
                String.slice (place + 1) end text :: found

             else
                found
            )

    else
        wordsFrom text end (place - 1) found



-- FOR ELM/PARSER


isSubString : String -> Int -> Int -> Int -> String -> ( Int, Int, Int )
isSubString part place row column text =
    if String.slice place (place + String.length part) text == part then
        after part (place + String.length part) row column

    else
        ( -1, row, column )


findSubString : String -> Int -> Int -> Int -> String -> ( Int, Int, Int )
findSubString part place row column text =
    let
        next =
            find part text place
    in
    if next < 0 then
        after (String.slice place (String.length text) text) -1 row column

    else
        after (String.slice place next text) next row column


{-| This place with the row and column after the text.
-}
after : String -> Int -> Int -> Int -> ( Int, Int, Int )
after passed place row column =
    let
        step c ( rows, columns ) =
            if c == '\n' then
                ( rows + 1, 1 )

            else
                ( rows, columns + 1 )

        ( lastRow, lastColumn ) =
            String.foldl step ( row, column ) passed
    in
    ( place, lastRow, lastColumn )


isSubChar : (Char -> Bool) -> Int -> String -> Int
isSubChar isGood place text =
    case String.uncons (String.slice place (place + 2) text) of
        Nothing ->
            -1

        Just ( c, _ ) ->
            if not (isGood c) then
                -1

            else if c == '\n' then
                -2

            else if Char.toCode c > 0xFFFF then
                place + 2

            else
                place + 1


isAsciiCode : Int -> Int -> String -> Bool
isAsciiCode code place text =
    codeAt place text == code


{-| The code of the character that starts here, or -1 at the end.
-}
codeAt : Int -> String -> Int
codeAt place text =
    case String.uncons (String.slice place (place + 1) text) of
        Just ( c, _ ) ->
            Char.toCode c

        Nothing ->
            -1


chompBase10 : Int -> String -> Int
chompBase10 place text =
    if digitAt place text < 10 then
        chompBase10 (place + 1) text

    else
        place


{-| What the hexadecimal digit here stands for, or 16 when there is none.
-}
digitAt : Int -> String -> Int
digitAt place text =
    let
        code =
            codeAt place text
    in
    if code >= 0x30 && code <= 0x39 then
        code - 0x30

    else if code >= 0x41 && code <= 0x46 then
        code - 0x41 + 10

    else if code >= 0x61 && code <= 0x66 then
        code - 0x61 + 10

    else
        16


consumeBase16 : Int -> String -> ( Int, Int )
consumeBase16 place text =
    consumeBase 16 place text


consumeBase : Int -> Int -> String -> ( Int, Int )
consumeBase base start text =
    consumeFrom base start text start (Just 0)


{-| `read` is the number so far, or nothing once it is too large.
-}
consumeFrom : Int -> Int -> String -> Int -> Maybe Int -> ( Int, Int )
consumeFrom base start text place read =
    let
        digit =
            digitAt place text
    in
    if digit < base then
        consumeFrom base start text (place + 1) (read |> Maybe.andThen (longer base digit))

    else
        case read of
            Just number ->
                ( place, number )

            Nothing ->
                if base == 10 && List.member (codeAt place text) [ 0x2E, 0x45, 0x65 ] then
                    ( place, 0 )

                else
                    ( start, 0 )


longer : Int -> Int -> Int -> Maybe Int
longer base digit number =
    if number <= (9223372036854775807 - digit) // base then
        Just (number * base + digit)

    else
        Nothing
