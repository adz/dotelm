module Lexing exposing (Comment(..), CommentKind(..), Kind(..), Problem, Token(..), scan)

{-| Cuts a source text into tokens and comments.

Text without mistakes takes the short way: a function that finds the end of a token gives -1 when something is wrong.
Only then `mistake` goes over that token again and finds out what it is.

-}

import Letters


type Kind
    = LowerName
    | UpperName
    | Wildcard
    | Number
    | Character
    | Text_
    | Piece
    | Symbol
    | Operator
    | Invalid Problem
    | End


type alias Problem =
    { expected : String
    , found : String
    , hint : String
    }


{-| After the text come the offset, line and column where it starts, and those where it ends. They are not in a record
of
their own, because there is a token for every few characters.
-}
type Token
    = Token Kind String Int Int Int Int Int Int


type CommentKind
    = LineComment
    | BlockComment
    | DocumentationComment


type Comment
    = Comment CommentKind String Int Int Int Int Int Int


type Place
    = Place Int Int Int


{-| A mistake, from one place to another. Reading goes on after the line of the second.
-}
type Mistake
    = Mistake Problem Place Place


scan : String -> ( List Token, List Comment )
scan source =
    between source 0 1 1 0 [] [] []



-- CHARACTERS


{-| The code of the character at a place, or -1 after the end.
-}
at : Int -> String -> Int
at place text =
    case List.head (String.toList (String.dropLeft place text)) of
        Just c ->
            Char.toCode c

        Nothing ->
            -1


{-| How many places a character takes in a text.
-}
units : Int -> Int
units c =
    if c > 0xFFFF then
        2

    else
        1


{-| Half a character reads as U+FFFD, which is also a character itself.
-}
isHalf : String -> Int -> Int -> Bool
isHalf source offset c =
    c == 0xFFFD && String.slice offset (offset + 1) source /= "�"


isOperator : Int -> Bool
isOperator c =
    (c == 33)
        || (c >= 35 && c <= 38)
        || (c == 42)
        || (c == 43)
        || (c >= 45 && c <= 47)
        || (c == 58)
        || (c >= 60 && c <= 63)
        || (c == 94)
        || (c == 124)
        || (c == 126)


isDigit : Int -> Bool
isDigit c =
    c >= 48 && c <= 57


isHex : Int -> Bool
isHex c =
    isDigit c || (c >= 65 && c <= 70) || (c >= 97 && c <= 102)


isInName : Int -> Bool
isInName c =
    (c >= 97 && c <= 122) || (c >= 65 && c <= 90) || isDigit c || c == 95 || (c > 127 && Letters.isLetter c)


{-| How many columns a part of one line takes.
-}
width : String -> Int -> Int -> Int
width source from to =
    String.slice from to source |> characters


characters : String -> Int
characters text =
    text |> String.toList |> List.length



-- TOKENS


{-| Between two tokens. The line and the column are those of the offset. `holes` has how many brackets were open at each
place where a text stopped for a value, the innermost first.
-}
between : String -> Int -> Int -> Int -> Int -> List Int -> List Comment -> List Token -> ( List Token, List Comment )
between source offset line column brackets holes comments tokens =
    let
        c =
            at offset source
    in
    if c == 32 || c == 13 then
        between source (offset + 1) line (column + 1) brackets holes comments tokens

    else if c == 10 then
        between source (offset + 1) (line + 1) 1 brackets holes comments tokens

    else if c == -1 then
        ( Token End "" offset line column offset line column :: tokens |> List.reverse
        , List.reverse comments
        )

    else if c == 45 && at (offset + 1) source == 45 then
        let
            end =
                lineEnd source offset

            text =
                String.slice offset end source

            next =
                column + characters text

            comment =
                Comment LineComment text offset line column end line next
        in
        between source end line next brackets holes (comment :: comments) tokens

    else if c == 123 && at (offset + 1) source == 45 then
        case blockEnd source 1 (offset + 2) line (column + 2) of
            Place end endLine endColumn ->
                if end < 0 then
                    case mistake source offset line column c of
                        Mistake problem from to ->
                            invalid problem from to
                                :: tokens
                                |> between source (offsetOf to) (lineOf to) (columnOf to) 0 [] comments

                else
                    let
                        kind =
                            if at (offset + 2) source == 124 then
                                DocumentationComment

                            else
                                BlockComment

                        comment =
                            Comment kind (String.slice offset end source) offset line column end endLine endColumn
                    in
                    between source end endLine endColumn brackets holes (comment :: comments) tokens

    else if c == 34 && at (offset + 1) source == 34 && at (offset + 2) source == 34 then
        case longEnd source (offset + 3) line (column + 3) of
            Place end endLine endColumn ->
                if end < 0 then
                    case mistake source offset line column c of
                        Mistake problem from to ->
                            let
                                rest =
                                    lineEnd source (offsetOf to)
                            in
                            between source
                                rest
                                (lineOf to)
                                (columnOf to + width source (offsetOf to) rest)
                                0
                                []
                                comments
                                (invalid problem from to :: tokens)

                else
                    Token Text_ (String.slice offset end source) offset line column end endLine endColumn
                        :: tokens
                        |> between source end endLine endColumn brackets holes comments

    else if c == 36 && at (offset + 1) source == 34 then
        piece source offset (offset + 2) line column brackets holes comments tokens

    else if c == 125 && List.head holes == Just brackets then
        piece source offset (offset + 1) line column brackets (List.drop 1 holes) comments tokens

    else
        let
            kind =
                kindAt c

            end =
                tokenEnd source offset c brackets kind
        in
        if end < 0 then
            case mistake source offset line column c of
                Mistake problem from to ->
                    let
                        rest =
                            lineEnd source (offsetOf to)
                    in
                    between source
                        rest
                        (lineOf to)
                        (columnOf to + width source (offsetOf to) rest)
                        0
                        []
                        comments
                        (invalid problem from to :: tokens)

        else
            let
                text =
                    String.slice offset end source

                next =
                    column + characters text

                token =
                    Token kind text offset line column end line next
            in
            between source end line next (bracketsAfter c brackets kind) holes comments (token :: tokens)


{-| A piece of a text with values in it: from its start or the brace after a value, to the next value or its end.
-}
piece :
    String
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> List Int
    -> List Comment
    -> List Token
    -> ( List Token, List Comment )
piece source offset inside line column brackets holes comments tokens =
    let
        end =
            if String.slice offset (offset + 4) source == "$\"\"\"" then
                -1

            else
                pieceEnd source inside
    in
    if end < 0 then
        case pieceMistake source (Place offset line column) inside (column + inside - offset) of
            Mistake problem from to ->
                let
                    rest =
                        lineEnd source (offsetOf to)
                in
                between source
                    rest
                    (lineOf to)
                    (columnOf to + width source (offsetOf to) rest)
                    0
                    []
                    comments
                    (invalid problem from to :: tokens)

    else
        let
            text =
                String.slice offset end source

            next =
                column + characters text

            after =
                if String.endsWith "{" text then
                    brackets :: holes

                else
                    holes
        in
        Token Piece text offset line column end line next
            :: tokens
            |> between source end line next brackets after comments


{-| Just after the quote or the brace that ends a piece. -1 when something is wrong. Two braces stand for one.
-}
pieceEnd : String -> Int -> Int
pieceEnd source offset =
    let
        c =
            at offset source

        isDouble =
            at (offset + 1) source == c
    in
    if c == 34 then
        offset + 1

    else if c == 123 && not isDouble then
        offset + 1

    else if c == 123 || (c == 125 && isDouble) then
        pieceEnd source (offset + 2)

    else if c == 92 then
        let
            after =
                escapeEnd source offset
        in
        if after < 0 then
            -1

        else
            pieceEnd source after

    else if c == 125 || c == 10 || c == 13 || c == -1 || isHalf source offset c then
        -1

    else
        pieceEnd source (offset + units c)


pieceMistake : String -> Place -> Int -> Int -> Mistake
pieceMistake source start offset column =
    let
        c =
            at offset source

        here =
            Place offset (lineOf start) column

        isDouble =
            at (offset + 1) source == c
    in
    if (c == 123 || c == 125) && isDouble then
        pieceMistake source start (offset + 2) (column + 2)

    else if c == 34 then
        wrong source "\"" "Values go in a text on one line, as in $\"Order {number}\"." here here

    else if c == 125 then
        wrong source "}}" "Write }} for a brace in a text with values, or { before the value." here here

    else if c == 92 && escapeEnd source offset > 0 then
        pieceMistake source start (escapeEnd source offset) (column + escapeEnd source offset - offset)

    else if c == 92 || c == 10 || c == 13 || c == -1 || isHalf source offset c then
        literalMistake source start "\"" 0 offset (lineOf start) column

    else
        pieceMistake source start (offset + units c) (column + 1)


invalid : Problem -> Place -> Place -> Token
invalid problem from to =
    Token (Invalid problem)
        ""
        (offsetOf from)
        (lineOf from)
        (columnOf from)
        (offsetOf to)
        (lineOf to)
        (columnOf to)


offsetOf : Place -> Int
offsetOf (Place offset _ _) =
    offset


lineOf : Place -> Int
lineOf (Place _ line _) =
    line


columnOf : Place -> Int
columnOf (Place _ _ column) =
    column


bracketsAfter : Int -> Int -> Kind -> Int
bracketsAfter c brackets kind =
    if kind /= Symbol then
        brackets

    else if c == 40 || c == 91 || c == 123 then
        brackets + 1

    else if (c == 41 || c == 93 || c == 125) && brackets > 0 then
        brackets - 1

    else
        brackets


{-| The kind of the token that starts with a character.
-}
kindAt : Int -> Kind
kindAt c =
    if c >= 97 && c <= 122 then
        LowerName

    else if c >= 65 && c <= 90 then
        UpperName

    else if c >= 48 && c <= 57 then
        Number

    else if c == 95 then
        Wildcard

    else if c == 34 then
        Text_

    else if c == 39 then
        Character

    else if c == 40 || c == 41 || c == 44 || c == 91 || c == 92 || c == 93 || c == 123 || c == 125 then
        Symbol

    else if isOperator c then
        Operator

    else if c > 127 && Letters.isUpper c then
        UpperName

    else if c > 127 && Letters.isLower c then
        LowerName

    else
        End


{-| Where the token at an offset ends, or -1 when something is wrong with it.
-}
tokenEnd : String -> Int -> Int -> Int -> Kind -> Int
tokenEnd source offset c brackets kind =
    case kind of
        LowerName ->
            nameEnd source (offset + units c)

        UpperName ->
            nameEnd source (offset + units c)

        Wildcard ->
            if isInName (at (offset + 1) source) then
                -1

            else
                offset + 1

        Number ->
            numberEnd source offset

        Operator ->
            operatorEnd source (offset + 1)

        Text_ ->
            textEnd source (offset + 1)

        Character ->
            characterEnd source (offset + 1)

        Symbol ->
            if brackets >= 128 && (c == 40 || c == 91 || c == 123) then
                -1

            else
                offset + 1

        _ ->
            -1


lineEnd : String -> Int -> Int
lineEnd source offset =
    let
        c =
            at offset source
    in
    if c == 10 || c == -1 then
        offset

    else
        lineEnd source (offset + units c)


nameEnd : String -> Int -> Int
nameEnd source offset =
    let
        c =
            at offset source
    in
    if isInName c then
        nameEnd source (offset + units c)

    else
        offset


operatorEnd : String -> Int -> Int
operatorEnd source offset =
    if isOperator (at offset source) then
        operatorEnd source (offset + 1)

    else
        offset


digitsEnd : String -> Int -> Int
digitsEnd source offset =
    if isDigit (at offset source) then
        digitsEnd source (offset + 1)

    else
        offset


hexEnd : String -> Int -> Int
hexEnd source offset =
    if isHex (at offset source) then
        hexEnd source (offset + 1)

    else
        offset


numberEnd : String -> Int -> Int
numberEnd source offset =
    let
        end =
            digitsEnd source offset

        next =
            at end source
    in
    if next /= 46 && next /= 101 && next /= 69 && next /= 120 && next <= 127 then
        if (end - offset > 1 && at offset source == 48) || isInName next then
            -1

        else
            end

    else
        case numberParts source offset of
            Ok other ->
                other

            Err _ ->
                -1


{-| Where a number ends, or what is wrong and where.
-}
numberParts : String -> Int -> Result ( String, String, Int ) Int
numberParts source offset =
    if at offset source == 48 && at (offset + 1) source == 120 then
        let
            end =
                hexEnd source (offset + 2)
        in
        if end == offset + 2 then
            Err ( "hexadecimal digit", "Add digits after 0x.", end )

        else
            alone source end

    else
        let
            whole =
                digitsEnd source offset

            digit =
                at (whole + 1) source
        in
        if whole - offset > 1 && at offset source == 48 then
            Err ( leadingZeroes, "Remove the extra leading zeroes.", whole )

        else if at whole source == 46 && isDigit digit then
            exponent source (digitsEnd source (whole + 1))

        else if at whole source == 46 && digit > 127 && Letters.isDigit digit then
            Err ( "ASCII decimal digit", "Use digits from 0 to 9 in numbers.", whole + 1 )

        else
            exponent source whole


leadingZeroes : String
leadingZeroes =
    "decimal without leading zeroes"


exponent : String -> Int -> Result ( String, String, Int ) Int
exponent source offset =
    let
        e =
            at offset source

        sign =
            at (offset + 1) source

        first =
            if sign == 43 || sign == 45 then
                offset + 2

            else
                offset + 1

        end =
            digitsEnd source first
    in
    if e /= 101 && e /= 69 then
        alone source offset

    else if end == first then
        Err ( "exponent digits", "Add digits after the exponent.", end )

    else
        alone source end


{-| A number, and a name or another number do not touch.
-}
alone : String -> Int -> Result ( String, String, Int ) Int
alone source offset =
    let
        c =
            at offset source
    in
    if isInName c || (c > 127 && Letters.isNumber c) then
        Err ( "end of number", "Separate the number and name with a space.", offset )

    else
        Ok offset


{-| Just after the closing quote of a text on one line.
-}
textEnd : String -> Int -> Int
textEnd source offset =
    let
        c =
            at offset source
    in
    if c == 34 then
        offset + 1

    else if c == 92 then
        let
            after =
                escapeEnd source offset
        in
        if after < 0 then
            -1

        else
            textEnd source after

    else if c == 10 || c == 13 || c == -1 || isHalf source offset c then
        -1

    else
        textEnd source (offset + units c)


characterEnd : String -> Int -> Int
characterEnd source offset =
    let
        c =
            at offset source

        after =
            if c == 92 then
                escapeEnd source offset

            else if c == 39 || c == 10 || c == 13 || c == -1 || isHalf source offset c then
                -1

            else
                offset + units c
    in
    if after >= 0 && at after source == 39 then
        after + 1

    else
        -1


escapeEnd : String -> Int -> Int
escapeEnd source offset =
    case escape source offset of
        Ok after ->
            after

        Err _ ->
            -1


{-| Just after the escape that starts at an offset, or what is wrong and where.
-}
escape : String -> Int -> Result ( String, String, Int ) Int
escape source offset =
    let
        c =
            at (offset + 1) source
    in
    if c == 110 || c == 114 || c == 116 || c == 92 || c == 34 || c == 39 then
        Ok (offset + 2)

    else if c == -1 then
        Err ( "escape character", "Complete the escape sequence.", offset + 1 )

    else if c == 117 && at (offset + 2) source == 123 then
        let
            end =
                hexEnd source (offset + 3)

            code =
                String.slice (offset + 3) end source |> String.foldl hexadecimal 0
        in
        if end - offset < 7 || end - offset > 9 || at end source /= 125 then
            Err
                ( "Unicode escape \\u{0000} through \\u{10FFFF}"
                , "Use four to six hexadecimal digits and a closing brace."
                , end
                )

        else if code > 0x0010FFFF || (code >= 0xD800 && code <= 0xDFFF) then
            Err ( "Unicode scalar value", "Use a non-surrogate code point at most 10FFFF.", end )

        else
            Ok (end + 1)

    else
        Err ( "valid escape", "Use a standard Elm escape such as \\n or \\u{0000}.", offset + 1 )


hexadecimal : Char -> Int -> Int
hexadecimal c before =
    let
        code =
            Char.toCode c

        digit =
            if code <= 57 then
                code - 48

            else if code <= 70 then
                code - 55

            else
                code - 87
    in
    before * 16 + digit


{-| Just after a comment that is this many levels deep. -1 when it is not closed.
-}
blockEnd : String -> Int -> Int -> Int -> Int -> Place
blockEnd source depth offset line column =
    if depth == 0 then
        Place offset line column

    else
        let
            c =
                at offset source
        in
        if c == -1 then
            Place -1 line column

        else if c == 123 && at (offset + 1) source == 45 then
            blockEnd source (depth + 1) (offset + 2) line (column + 2)

        else if c == 45 && at (offset + 1) source == 125 then
            blockEnd source (depth - 1) (offset + 2) line (column + 2)

        else if c == 10 then
            blockEnd source depth (offset + 1) (line + 1) 1

        else
            blockEnd source depth (offset + units c) line (column + 1)


{-| Just after a text of several lines. -1 when something is wrong with it.
-}
longEnd : String -> Int -> Int -> Int -> Place
longEnd source offset line column =
    let
        c =
            at offset source
    in
    if c == 34 && at (offset + 1) source == 34 && at (offset + 2) source == 34 then
        Place (offset + 3) line (column + 3)

    else if c == 92 then
        let
            after =
                escapeEnd source offset
        in
        if after < 0 then
            Place -1 line column

        else
            longEnd source after line (column + after - offset)

    else if c == 10 then
        longEnd source (offset + 1) (line + 1) 1

    else if c == -1 || isHalf source offset c then
        Place -1 line column

    else
        longEnd source (offset + units c) line (column + 1)



-- MISTAKES


{-| What is wrong with the token at an offset, which starts with the character `c`.
-}
mistake : String -> Int -> Int -> Int -> Int -> Mistake
mistake source offset line column c =
    let
        start =
            Place offset line column
    in
    if c == 9 then
        wrong source "spaces" "Replace the tab with spaces." start start

    else if c == 123 && at (offset + 1) source == 45 then
        commentMistake source start (offset + 2) line (column + 2)

    else if isHalf source offset c then
        halfMistake source start

    else if c == 95 then
        let
            end =
                nameEnd source offset
        in
        Place end line (column + width source offset end)
            |> wrong source "wildcard _" "Use a lowercase letter to begin a name." start

    else if isDigit c then
        case numberParts source offset of
            Err ( expected, hint, end ) ->
                let
                    to =
                        Place end line (column + end - offset)
                in
                if expected == leadingZeroes then
                    Mistake (Problem expected (String.slice offset end source) hint) start to

                else
                    wrong source expected hint start to

            Ok _ ->
                unexpected source start

    else if c == 34 && at (offset + 1) source == 34 && at (offset + 2) source == 34 then
        literalMistake source start "\"\"\"" 0 (offset + 3) line (column + 3)

    else if c == 34 then
        literalMistake source start "\"" 0 (offset + 1) line (column + 1)

    else if c == 39 then
        literalMistake source start "'" 0 (offset + 1) line (column + 1)

    else if c == 40 || c == 91 || c == 123 then
        wrong source "nesting at most 128 levels" "Split the expression into smaller definitions." start start

    else
        unexpected source start


unexpected : String -> Place -> Mistake
unexpected source start =
    wrong source "Elm token" "Remove the unexpected character." start start


halfMistake : String -> Place -> Mistake
halfMistake source place =
    wrong source
        "Unicode scalar value"
        "Replace the isolated UTF-16 surrogate with a complete Unicode character."
        place
        place


{-| What was found is what is at the second place.
-}
wrong : String -> String -> String -> Place -> Place -> Mistake
wrong source expected hint from to =
    let
        end =
            offsetOf to

        found =
            if end >= String.length source then
                "end of input"

            else
                "'" ++ String.slice end (end + 1) source ++ "'"
    in
    Mistake (Problem expected found hint) from to


{-| A comment that is not closed goes on to the end of the text.
-}
commentMistake : String -> Place -> Int -> Int -> Int -> Mistake
commentMistake source start offset line column =
    let
        c =
            at offset source
    in
    if c == -1 then
        wrong source "-}" "Close the block comment." start (Place offset line column)

    else if c == 10 then
        commentMistake source start (offset + 1) (line + 1) 1

    else
        commentMistake source start (offset + units c) line (column + 1)


{-| The first thing wrong in a text or a character, after `count` characters of it.
-}
literalMistake : String -> Place -> String -> Int -> Int -> Int -> Int -> Mistake
literalMistake source start quote count offset line column =
    let
        c =
            at offset source

        here =
            Place offset line column

        isLong =
            String.length quote == 3
    in
    if c == -1 then
        wrong source quote "Close the literal." start here

    else if String.slice offset (offset + String.length quote) source == quote then
        Place (offset + 1) line (column + 1)
            |> wrong source "one Unicode character" "Put exactly one character in single quotes." start

    else if (c == 10 || c == 13) && not isLong then
        wrong source quote "Close the literal before the newline." start here

    else if c == 10 then
        literalMistake source start quote (count + 1) (offset + 1) (line + 1) 1

    else if c == 92 then
        case escape source offset of
            Ok after ->
                literalMistake source start quote (count + 1) after line (column + after - offset)

            Err ( expected, hint, end ) ->
                wrong source expected hint here (Place end line (column + end - offset))

    else if isHalf source offset c then
        halfMistake source here

    else
        literalMistake source start quote (count + 1) (offset + units c) line (column + 1)
