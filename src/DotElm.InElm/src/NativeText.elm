module NativeText exposing
    ( contains
    , endsWith
    , filter
    , foldr
    , indexes
    , lines
    , map
    , split
    , startsWith
    , trim
    , trimLeft
    , trimRight
    , uncons
    , words
    )

{-| Text functions in Elm, made of the few that are written in C: length, slice, append, cons, foldl and the character
at a place.
-}


startsWith : String -> String -> Bool
startsWith part text =
    String.slice 0 (String.length part) text == part


contains : String -> String -> Bool
contains part text =
    find part text 0 >= 0


endsWith : String -> String -> Bool
endsWith part text =
    let
        from =
            String.length text - String.length part
    in
    from >= 0 && String.slice from (String.length text) text == part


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


uncons : String -> Maybe ( Char, String )
uncons text =
    case List.head (String.toList (String.dropLeft 0 text)) of
        Just first ->
            Just ( first, String.slice (String.length (String.cons first "")) (String.length text) text )

        Nothing ->
            Nothing


lines : String -> List String
lines text =
    split "\n" text


isSpace : String -> Bool
isSpace letter =
    letter == " " || letter == "\n" || letter == "\t" || letter == "\u{000D}"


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
