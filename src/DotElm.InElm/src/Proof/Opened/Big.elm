module Proof.Opened.Big exposing
    ( add
    , compare
    , formatInteger
    , isWithinInt64
    , literal
    , multiply
    , subtract
    , wholeFromSource
    )

{-| Signed decimal whole numbers of any size, as the solver writes them before sharing.
-}

import Char


minimumText : String
minimumText =
    "-9223372036854775808"


maximumText : String
maximumText =
    "9223372036854775807"


isWithinInt64 : String -> Bool
isWithinInt64 value =
    compare value minimumText /= LT && compare value maximumText /= GT


{-| The solver's form: a negative number is wrapped as `(- 5)`.
-}
formatInteger : String -> String
formatInteger value =
    if String.startsWith "-" value then
        "(- " ++ String.dropLeft 1 value ++ ")"

    else
        value


wholeFromSource : String -> Maybe String
wholeFromSource digits =
    if digits == "" then
        Nothing

    else if String.all Char.isDigit digits then
        Just (stripLeadingZeros digits)

    else if String.startsWith "-" digits && String.all Char.isDigit (String.dropLeft 1 digits) then
        if String.all (\letter -> letter == '0') (String.dropLeft 1 digits) then
            Just "0"

        else
            Just ("-" ++ stripLeadingZeros (String.dropLeft 1 digits))

    else
        Nothing


stripLeadingZeros : String -> String
stripLeadingZeros digits =
    let
        trimmed =
            digits
                |> String.toList
                |> dropLeadingZeros
                |> String.fromList
    in
    if trimmed == "" then
        "0"

    else
        trimmed


dropLeadingZeros : List Char -> List Char
dropLeadingZeros letters =
    case letters of
        [] ->
            []

        letter :: rest ->
            if letter == '0' then
                dropLeadingZeros rest

            else
                letters


normalize : String -> Maybe String
normalize text =
    if text == "" then
        Nothing

    else if String.startsWith "-" text then
        wholeFromSource (String.dropLeft 1 text)
            |> Maybe.map negateCanonical

    else if String.startsWith "+" text then
        wholeFromSource (String.dropLeft 1 text)

    else
        wholeFromSource text


negateCanonical : String -> String
negateCanonical value =
    if value == "0" then
        "0"

    else if String.startsWith "-" value then
        String.dropLeft 1 value

    else
        "-" ++ value


literal : String -> Maybe String
literal text =
    case normalize text of
        Just value ->
            if isWithinInt64 value then
                Just value

            else
                Nothing

        Nothing ->
            if String.startsWith "(- " text && String.endsWith ")" text then
                let
                    inner =
                        String.slice 3 (String.length text - 1) text
                in
                if String.contains " " inner then
                    Nothing

                else
                    wholeFromSource inner
                        |> Maybe.map negateCanonical
                        |> Maybe.andThen
                            (\value ->
                                if isWithinInt64 value then
                                    Just value

                                else
                                    Nothing
                            )

            else
                Nothing


compare : String -> String -> Order
compare left right =
    let
        ( leftNegative, leftMagnitude ) =
            signOf left

        ( rightNegative, rightMagnitude ) =
            signOf right
    in
    if leftNegative && not rightNegative then
        LT

    else if not leftNegative && rightNegative then
        GT

    else if leftNegative then
        flipOrder (compareMagnitude leftMagnitude rightMagnitude)

    else
        compareMagnitude leftMagnitude rightMagnitude


flipOrder : Order -> Order
flipOrder order =
    case order of
        LT ->
            GT

        EQ ->
            EQ

        GT ->
            LT


signOf : String -> ( Bool, String )
signOf value =
    if String.startsWith "-" value then
        ( True, String.dropLeft 1 value )

    else
        ( False, value )


add : String -> String -> String
add left right =
    let
        ( leftNegative, leftMagnitude ) =
            signOf left

        ( rightNegative, rightMagnitude ) =
            signOf right
    in
    if leftNegative == rightNegative then
        signed leftNegative (fromDigits (addDigits (digitsOf leftMagnitude) (digitsOf rightMagnitude)))

    else if compareMagnitude leftMagnitude rightMagnitude == GT then
        signed leftNegative (fromDigits (subtractDigits (digitsOf leftMagnitude) (digitsOf rightMagnitude)))

    else
        signed rightNegative (fromDigits (subtractDigits (digitsOf rightMagnitude) (digitsOf leftMagnitude)))


subtract : String -> String -> String
subtract left right =
    add left (negateCanonical right)


multiply : String -> String -> String
multiply left right =
    let
        ( leftNegative, leftMagnitude ) =
            signOf left

        ( rightNegative, rightMagnitude ) =
            signOf right

        result =
            multiplyDigits (digitsOf leftMagnitude) (digitsOf rightMagnitude)
    in
    if result == "0" then
        "0"

    else
        signed (leftNegative /= rightNegative) result


signed : Bool -> String -> String
signed isNegative magnitude =
    if magnitude == "0" then
        "0"

    else if isNegative then
        "-" ++ magnitude

    else
        magnitude


compareMagnitude : String -> String -> Order
compareMagnitude left right =
    let
        leftDigits =
            digitsOf left

        rightDigits =
            digitsOf right
    in
    if List.length leftDigits /= List.length rightDigits then
        if List.length leftDigits < List.length rightDigits then
            LT

        else
            GT

    else
        compareDigits leftDigits rightDigits


compareDigits : List Int -> List Int -> Order
compareDigits left right =
    case ( left, right ) of
        ( [], [] ) ->
            EQ

        ( leftDigit :: leftRest, rightDigit :: rightRest ) ->
            if leftDigit /= rightDigit then
                if leftDigit < rightDigit then
                    LT

                else
                    GT

            else
                compareDigits leftRest rightRest

        ( _, _ ) ->
            EQ


digitsOf : String -> List Int
digitsOf magnitude =
    magnitude
        |> String.toList
        |> List.reverse
        |> List.map digitValue
        |> trimDigits


trimDigits : List Int -> List Int
trimDigits digits =
    case List.reverse digits of
        [] ->
            []

        reversed ->
            reversed
                |> dropZeroDigits
                |> List.reverse


dropZeroDigits : List Int -> List Int
dropZeroDigits digits =
    case digits of
        [] ->
            []

        digit :: rest ->
            if digit == 0 then
                dropZeroDigits rest

            else
                digits


digitValue : Char -> Int
digitValue letter =
    Char.toCode letter - 48


fromDigits : List Int -> String
fromDigits digits =
    case trimDigits digits of
        [] ->
            "0"

        trimmed ->
            trimmed
                |> List.reverse
                |> List.map String.fromInt
                |> String.concat


addDigits : List Int -> List Int -> List Int
addDigits left right =
    addDigitsCarry 0 left right


addDigitsCarry : Int -> List Int -> List Int -> List Int
addDigitsCarry carry left right =
    case ( left, right ) of
        ( [], [] ) ->
            if carry == 0 then
                []

            else
                [ carry ]

        ( leftDigit :: leftRest, rightDigit :: rightRest ) ->
            let
                total =
                    leftDigit + rightDigit + carry
            in
            modBy 10 total :: addDigitsCarry (total // 10) leftRest rightRest

        ( leftDigit :: leftRest, [] ) ->
            let
                total =
                    leftDigit + carry
            in
            modBy 10 total :: addDigitsCarry (total // 10) leftRest []

        ( [], rightDigit :: rightRest ) ->
            let
                total =
                    rightDigit + carry
            in
            modBy 10 total :: addDigitsCarry (total // 10) [] rightRest


subtractDigits : List Int -> List Int -> List Int
subtractDigits left right =
    subtractDigitsBorrow 0 left right


subtractDigitsBorrow : Int -> List Int -> List Int -> List Int
subtractDigitsBorrow borrow left right =
    case ( left, right ) of
        ( [], [] ) ->
            []

        ( leftDigit :: leftRest, rightDigit :: rightRest ) ->
            let
                difference =
                    leftDigit - rightDigit - borrow
            in
            if difference < 0 then
                modBy 10 (difference + 10) :: subtractDigitsBorrow 1 leftRest rightRest

            else
                difference :: subtractDigitsBorrow 0 leftRest rightRest

        ( leftDigit :: leftRest, [] ) ->
            let
                difference =
                    leftDigit - borrow
            in
            if difference < 0 then
                modBy 10 (difference + 10) :: subtractDigitsBorrow 1 leftRest []

            else
                difference :: subtractDigitsBorrow 0 leftRest []

        ( [], _ :: _ ) ->
            []


multiplyDigits : List Int -> List Int -> String
multiplyDigits left right =
    List.foldl
        (\( index, digit ) total -> addDigits total (shifted (timesDigit digit left) index))
        []
        (List.indexedMap Tuple.pair right)
        |> fromDigits


shifted : List Int -> Int -> List Int
shifted digits amount =
    List.repeat amount 0 ++ digits


timesDigit : Int -> List Int -> List Int
timesDigit multiplier digits =
    timesDigitCarry multiplier 0 digits


timesDigitCarry : Int -> Int -> List Int -> List Int
timesDigitCarry multiplier carry digits =
    case digits of
        [] ->
            if carry == 0 then
                []

            else
                carry :: []

        digit :: rest ->
            let
                total =
                    digit * multiplier + carry
            in
            modBy 10 total :: timesDigitCarry multiplier (total // 10) rest
