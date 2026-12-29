module Messages.Written exposing (read)

{-| Reads the text of a grammar. What the parts say about each other is for `Messages.Rules`.
-}

import Letters
import Messages.Grammar exposing (..)


type Token
    = Word String
    | Digits Int
    | Sign String


{-| What is left of one line, from the left.
-}
type alias Line =
    { number : Int, left : List Token }


type alias Taken value =
    Result Problem ( value, Line )


{-| A line of the text: how far it is indented, and what is on it.
-}
type alias Row =
    { indent : Int, line : Line }


wrong : Int -> String -> Result Problem value
wrong line text =
    Err { line = line, text = text }



-- TOKENS


isLetter : Char -> Bool
isLetter sign =
    sign == '_' || Letters.isLetter (Char.toCode sign)


isDigit : Char -> Bool
isDigit sign =
    Letters.isDigit (Char.toCode sign)


tokens : Int -> List Token -> List Char -> Result Problem (List Token)
tokens line found left =
    case left of
        [] ->
            Ok (List.reverse found)

        '-' :: '-' :: _ ->
            Ok (List.reverse found)

        '.' :: '.' :: rest ->
            tokens line (Sign ".." :: found) rest

        sign :: rest ->
            if isLetter sign then
                let
                    ( word, following ) =
                        reach (\next -> isLetter next || isDigit next) [] left
                in
                tokens line (Word word :: found) following

            else if isDigit sign then
                let
                    ( digits, following ) =
                        reach (\next -> next /= '_' && (isLetter next || isDigit next)) [] left
                in
                case numberOf digits of
                    Just number ->
                        tokens line (Digits number :: found) following

                    Nothing ->
                        wrong line $"`{digits}` is no number"

            else if isSpace sign then
                tokens line found rest

            else
                tokens line (Sign (String.fromChar sign) :: found) rest


isSpace : Char -> Bool
isSpace sign =
    String.trim (String.fromChar sign) == ""


reach : (Char -> Bool) -> List Char -> List Char -> ( String, List Char )
reach test found left =
    case left of
        sign :: rest ->
            if test sign then
                reach test (sign :: found) rest

            else
                ( String.fromList (List.reverse found), left )

        [] ->
            ( String.fromList (List.reverse found), [] )


numberOf : String -> Maybe Int
numberOf text =
    if String.startsWith "0x" (String.toLower text) then
        hexadecimal (String.dropLeft 2 text)

    else
        String.toInt text


{-| At most fifteen digits, as more do not fit in a whole number.
-}
hexadecimal : String -> Maybe Int
hexadecimal digits =
    if digits == "" || String.length digits > 15 then
        Nothing

    else
        digits
            |> String.toLower
            |> String.toList
            |> List.foldl
                (\digit sum ->
                    case ( sum, String.indexes (String.fromChar digit) "0123456789abcdef" ) of
                        ( Just before, [ value ] ) ->
                            Just (before * 16 + value)

                        _ ->
                            Nothing
                )
                (Just 0)


{-| The lines that have something on them.
-}
rows : String -> Result Problem (List Row)
rows text =
    text
        |> String.replace "\u{000D}\n" "\n"
        |> String.split "\n"
        |> List.indexedMap
            (\index line ->
                tokens (index + 1) [] (String.toList line)
                    |> Result.map
                        (\found ->
                            { indent = String.length line - String.length (String.trimLeft line)
                            , line = { number = index + 1, left = found }
                            }
                        )
            )
        |> together
        |> Result.map (List.filter (\row -> not (List.isEmpty row.line.left)))


together : List (Result problem value) -> Result problem (List value)
together results =
    List.foldr (Result.map2 (::)) (Ok []) results



-- PARTS OF A LINE


expected : String -> Line -> Result Problem value
expected what line =
    let
        found =
            case line.left of
                [] ->
                    "the end of the line"

                (Word word) :: _ ->
                    $"`{word}`"

                (Digits digits) :: _ ->
                    $"`{digits}`"

                (Sign sign) :: _ ->
                    $"`{sign}`"
    in
    wrong line.number $"expected {what}, and found {found}"


andThen : (value -> Line -> Result Problem next) -> Taken value -> Result Problem next
andThen more taken =
    taken |> Result.andThen (\( value, line ) -> more value line)


{-| The next word, or an error that says what should be there.
-}
name : String -> Line -> Taken String
name what line =
    case line.left of
        (Word word) :: rest ->
            Ok ( word, { line | left = rest } )

        _ ->
            expected what line


integer : Line -> Taken Int
integer line =
    case line.left of
        (Digits digits) :: rest ->
            Ok ( digits, { line | left = rest } )

        (Sign "-") :: (Digits digits) :: rest ->
            Ok ( -digits, { line | left = rest } )

        _ ->
            expected "a number" line


{-| The line after this token, if it comes next.
-}
after : Token -> Line -> Maybe Line
after token line =
    case line.left of
        next :: rest ->
            if next == token then
                Just { line | left = rest }

            else
                Nothing

        [] ->
            Nothing


needs : String -> Line -> Result Problem Line
needs sign line =
    case after (Sign sign) line of
        Just rest ->
            Ok rest

        Nothing ->
            expected $"`{sign}`" line


end : value -> Line -> Result Problem value
end value line =
    if List.isEmpty line.left then
        Ok value

    else
        expected "the end of the line" line


{-| Things between parentheses, with commas.
-}
inside : (Line -> Taken item) -> Line -> Taken (List item)
inside one line =
    needs "(" line |> Result.andThen (items one [])


items : (Line -> Taken item) -> List item -> Line -> Taken (List item)
items one found line =
    one line
        |> andThen
            (\item next ->
                case after (Sign ",") next of
                    Just rest ->
                        items one (item :: found) rest

                    Nothing ->
                        needs ")" next |> Result.map (\rest -> ( List.reverse (item :: found), rest ))
            )


{-| One thing between parentheses.
-}
insideOne : (Line -> Taken item) -> Line -> Taken item
insideOne one line =
    needs "(" line
        |> Result.andThen one
        |> andThen (\item next -> needs ")" next |> Result.map (\rest -> ( item, rest )))


{-| What a message is given, when it is given something.
-}
givens : Line -> Taken (List Formula)
givens line =
    if List.head line.left == Just (Sign "(") then
        inside formula line

    else
        Ok ( [], line )


kindOf : String -> Line -> Taken Kind
kindOf what line =
    name what line
        |> andThen
            (\word rest ->
                let
                    first =
                        String.left 1 word

                    bits =
                        String.toInt (String.dropLeft 1 word) |> Maybe.withDefault 0

                    isUpper =
                        String.toList first |> List.any (Char.toCode >> Letters.isUpper)
                in
                if first == "u" && List.member bits [ 8, 16, 32 ] then
                    Ok ( Unsigned bits, rest )

                else if first == "s" && List.member bits [ 8, 16, 32 ] then
                    Ok ( Signed bits, rest )

                else if List.member first [ "u", "s", "f" ] && bits > 0 then
                    wrong line.number $"`{word}` can't be read yet: use 8, 16 or 32 bits"

                else if isUpper then
                    Ok ( Other word, rest )

                else
                    wrong line.number
                        $"`{word}` is no type: expected one such as u8, s16, or the name of a message"
            )


{-| A formula, with `*` and `/` before `+` and `-`.
-}
formula : Line -> Taken Formula
formula line =
    product line |> andThen (joined [ "+", "-" ] product)


product : Line -> Taken Formula
product line =
    single line |> andThen (joined [ "*", "/" ] single)


joined : List String -> (Line -> Taken Formula) -> Formula -> Line -> Taken Formula
joined signs one left line =
    case line.left of
        (Sign sign) :: rest ->
            if List.member sign signs then
                one { line | left = rest } |> andThen (\right next -> joined signs one (Combined sign left right) next)

            else
                Ok ( left, line )

        _ ->
            Ok ( left, line )


single : Line -> Taken Formula
single line =
    case line.left of
        (Digits digits) :: rest ->
            Ok ( Number digits, { line | left = rest } )

        (Word word) :: rest ->
            Ok ( Named word, { line | left = rest } )

        (Sign "(") :: _ ->
            insideOne formula line

        _ ->
            expected "a number, a name or `(`" line


orderOf : String -> Maybe ByteOrder
orderOf word =
    case word of
        "bigEndian" ->
            Just BigEndian

        "littleEndian" ->
            Just LittleEndian

        _ ->
            Nothing



-- FIELDS


{-| What stands behind `=`: a formula, or a call of an Elm function such as `Checksum.modbus(unit, body)`.
-}
exact : Line -> Taken Limit
exact line =
    formula line
        |> andThen
            (\whole next ->
                case ( whole, after (Sign ".") next ) of
                    ( Named first, Just rest ) ->
                        path first rest
                            |> andThen
                                (\elm open ->
                                    inside (name "the name of a field") open
                                        |> Result.map (\( fields, left ) -> ( Checksum elm fields, left ))
                                )

                    _ ->
                        Ok ( Is whole, next )
            )


path : String -> Line -> Taken String
path before line =
    name "the name of a function" line
        |> andThen
            (\word next ->
                case after (Sign ".") next of
                    Just rest ->
                        path $"{before}.{word}" rest

                    Nothing ->
                        Ok ( $"{before}.{word}", next )
            )


field : String -> Line -> Result Problem Field
field named line =
    kindOf "a type" line
        |> andThen
            (\kind rest ->
                limited
                    { name = named
                    , kind = kind
                    , limits = []
                    , times = Once
                    , size = Nothing
                    , order = Nothing
                    , line = line.number
                    }
                    rest
            )


{-| The field with all that limits it, up to the end of the line.
-}
limited : Field -> Line -> Result Problem Field
limited made line =
    let
        limit ( found, rest ) =
            limited { made | limits = made.limits ++ [ found ] } rest

        times ( found, rest ) =
            if made.times /= Once then
                wrong line.number "says twice how many there are"

            else
                limited { made | times = found } rest
    in
    case ( line.left, after (Sign "=") line ) of
        ( [], _ ) ->
            Ok made

        ( _, Just rest ) ->
            exact rest |> Result.andThen limit

        _ ->
            name "what limits it" line
                |> andThen
                    (\word rest ->
                        case ( word, orderOf word ) of
                            ( _, Just order ) ->
                                limited { made | order = Just order } rest

                            ( "range", _ ) ->
                                insideOne range rest |> Result.andThen limit

                            ( "oneOf", _ ) ->
                                inside integer rest
                                    |> Result.andThen (\( values, next ) -> limit ( OneOf values, next ))

                            ( "repeat", _ ) ->
                                insideOne formula rest
                                    |> Result.andThen (\( count, next ) -> times ( Repeat count, next ))

                            ( "size", _ ) ->
                                insideOne formula rest
                                    |> Result.andThen (\( size, next ) -> limited { made | size = Just size } next)

                            ( "untilEnd", _ ) ->
                                most rest |> Result.andThen (\( count, next ) -> times ( UntilEnd count, next ))

                            _ ->
                                wrong line.number $"`{word}` is no limit that can be read yet"
                    )


range : Line -> Taken Limit
range line =
    integer line
        |> andThen
            (\low next ->
                needs ".." next
                    |> Result.andThen integer
                    |> andThen
                        (\high rest ->
                            if low > high then
                                wrong line.number $"{low} is more than {high}"

                            else
                                Ok ( Range low high, rest )
                        )
            )


{-| At most so many, for what goes on to the end.
-}
most : Line -> Taken Int
most line =
    name "`max`, as what is read must have an end" line
        |> andThen
            (\word rest ->
                if word == "max" then
                    insideOne integer rest

                else
                    wrong line.number "expected `max(...)` after `untilEnd`, as what is read must have an end"
            )



-- MESSAGES


{-| The rows that belong to the one before them, and the rest.
-}
under : Int -> List Row -> ( List Row, List Row )
under indent left =
    case left of
        row :: rest ->
            if row.indent > indent then
                let
                    ( within, others ) =
                        under indent rest
                in
                ( row :: within, others )

            else
                ( [], left )

        [] ->
            ( [], [] )


branch : Row -> Result Problem Branch
branch row =
    let
        looked =
            case after (Word "else") row.line of
                Just rest ->
                    Ok ( Nothing, rest )

                Nothing ->
                    integer row.line |> Result.map (Tuple.mapFirst Just)
    in
    looked
        |> andThen
            (\number next ->
                name "the name of a message" next
                    |> andThen
                        (\follows rest ->
                            givens rest
                                |> andThen
                                    (\given ->
                                        end
                                            { value = number
                                            , message = follows
                                            , given = given
                                            , line = row.line.number
                                            }
                                    )
                        )
            )


parts : List Row -> Result Problem (List Part)
parts left =
    case left of
        [] ->
            Ok []

        row :: following ->
            let
                ( within, rest ) =
                    under row.indent following
            in
            name "the name of a field, or `switch`" row.line
                |> andThen (part within)
                |> Result.andThen (\found -> parts rest |> Result.map ((::) found))


part : List Row -> String -> Line -> Result Problem Part
part within word line =
    if word == "switch" then
        insideOne (name "the name of a field") line
            |> andThen end
            |> Result.andThen
                (\looked ->
                    if List.isEmpty within then
                        wrong line.number "this switch has no branches"

                    else
                        List.map branch within |> together |> Result.map (Switch looked)
                )

    else
        needs ":" line
            |> Result.andThen (field word)
            |> Result.andThen
                (\found ->
                    case within of
                        [] ->
                            Ok (OneField found)

                        extra :: _ ->
                            expected "a field, as far to the left as the one above it" extra.line
                )


message : List Row -> Line -> Result Problem Message
message within line =
    name "the name of the message" line
        |> andThen
            (\named rest ->
                described
                    { name = named
                    , body = Nothing
                    , inputs = []
                    , reply = Nothing
                    , parts = []
                    , line = line.number
                    }
                    rest
            )
        |> Result.andThen (\made -> parts within |> Result.map (\found -> { made | parts = found }))


{-| What a message needs, and what answers it.
-}
described : Message -> Line -> Result Problem Message
described made line =
    if List.isEmpty line.left then
        Ok made

    else
        name "`input` or `reply`" line
            |> andThen
                (\word rest ->
                    case word of
                        "input" ->
                            inside input rest |> andThen (\found -> described { made | inputs = found })

                        "reply" ->
                            insideOne answer rest |> andThen (\found -> described { made | reply = Just found })

                        _ ->
                            wrong line.number $"expected `input` or `reply`, and found `{word}`"
                )


input : Line -> Taken ( String, Kind )
input line =
    name "a name" line
        |> andThen
            (\named next ->
                needs ":" next
                    |> Result.andThen (kindOf "a type")
                    |> Result.map (Tuple.mapFirst (Tuple.pair named))
            )


answer : Line -> Taken ( String, List Formula )
answer line =
    name "the name of a message" line
        |> andThen (\named rest -> givens rest |> Result.map (Tuple.mapFirst (Tuple.pair named)))


frame : List Row -> Line -> Result Problem Message
frame within line =
    name "the name of the frame" line
        |> andThen
            (\named rest ->
                insideOne (name "a name for the message inside") rest
                    |> andThen end
                    |> Result.andThen
                        (\body ->
                            parts within
                                |> Result.map
                                    (\found ->
                                        { name = named
                                        , body = Just body
                                        , inputs = []
                                        , reply = Nothing
                                        , parts = found
                                        , line = line.number
                                        }
                                    )
                        )
            )


names : List Row -> Line -> Result Problem Names
names within line =
    name "a name" line
        |> andThen
            (\named next ->
                needs ":" next
                    |> Result.andThen (kindOf "a type")
                    |> andThen
                        (\kind rest ->
                            case kind of
                                Unsigned bits ->
                                    end bits rest

                                _ ->
                                    wrong line.number "named values are numbers without a sign, such as u8"
                        )
                    |> Result.andThen
                        (\bits ->
                            List.map namedValue within
                                |> together
                                |> Result.map
                                    (\found ->
                                        { name = named
                                        , bits = bits
                                        , values =
                                            List.filterMap
                                                (\( number, word ) -> Maybe.map (\known -> ( known, word )) number)
                                                found
                                        , rest =
                                            found
                                                |> List.filter (\( number, _ ) -> number == Nothing)
                                                |> List.head
                                                |> Maybe.map Tuple.second
                                        , line = line.number
                                        }
                                    )
                        )
            )


namedValue : Row -> Result Problem ( Maybe Int, String )
namedValue row =
    case after (Word "else") row.line of
        Just rest ->
            name "a name" rest |> andThen (\word -> end ( Nothing, word ))

        Nothing ->
            integer row.line
                |> andThen (\number next -> name "a name" next |> andThen (\word -> end ( Just number, word )))



-- THE WHOLE


{-| What the text says, or what is wrong with a line of it by itself.
-}
read : String -> Result Problem Grammar
read text =
    rows text
        |> Result.andThen
            (\found ->
                case found of
                    first :: rest ->
                        case after (Word "grammar") first.line of
                            Just line ->
                                heading line |> Result.andThen (declarations rest)

                            Nothing ->
                                expected "`grammar` and its name" first.line

                    [] ->
                        wrong 1 "there is nothing in this grammar"
            )


heading : Line -> Result Problem Grammar
heading line =
    name "the name of the grammar" line
        |> andThen dotted
        |> andThen
            (\named rest ->
                if List.isEmpty rest.left then
                    Ok ( ( named, Nothing ), rest )

                else
                    name "a byte order" rest |> Result.map (Tuple.mapFirst (\word -> ( named, orderOf word )))
            )
        |> andThen end
        |> Result.map (\( named, order ) -> { name = named, order = order, names = [], messages = [] })


dotted : String -> Line -> Taken String
dotted before line =
    case after (Sign ".") line of
        Just rest ->
            name "the rest of the name" rest |> andThen (\word -> dotted $"{before}.{word}")

        Nothing ->
            Ok ( before, line )


declarations : List Row -> Grammar -> Result Problem Grammar
declarations left made =
    case left of
        [] ->
            Ok made

        row :: following ->
            let
                ( within, rest ) =
                    under row.indent following

                withMessage found =
                    { made | messages = made.messages ++ [ found ] }
            in
            name "`message`, `frame` or `values`" row.line
                |> andThen
                    (\word line ->
                        case word of
                            "message" ->
                                message within line |> Result.map withMessage

                            "frame" ->
                                frame within line |> Result.map withMessage

                            "values" ->
                                names within line |> Result.map (\found -> { made | names = made.names ++ [ found ] })

                            _ ->
                                wrong line.number $"expected `message`, `frame` or `values`, and found `{word}`"
                    )
                |> Result.andThen (declarations rest)
