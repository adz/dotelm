module Numbers exposing (decimal, isFloatZero, isWhole)

{-| Numbers as the source writes them. They are kept as texts, because an Int can be too small for them.
-}


isWhole : String -> Bool
isWhole digits =
    String.startsWith "0x" digits || String.all Char.isDigit digits


{-| Whether this is zero, written with a point or an exponent.
-}
isFloatZero : String -> Bool
isFloatZero digits =
    not (isWhole digits) && beforeExponent (String.toList digits)


beforeExponent : List Char -> Bool
beforeExponent digits =
    case digits of
        [] ->
            True

        digit :: rest ->
            digit == 'e' || digit == 'E' || ((digit == '0' || digit == '.') && beforeExponent rest)


{-| A whole number in decimal, whatever its size.
-}
decimal : String -> String
decimal digits =
    if String.startsWith "0x" digits then
        digits
            |> String.dropLeft 2
            |> String.toList
            |> List.foldl (\digit number -> timesSixteen (valueOf digit) number) []
            |> List.reverse
            |> List.map String.fromInt
            |> String.concat
            |> orZero

    else
        digits


orZero : String -> String
orZero text =
    if text == "" then
        "0"

    else
        text


valueOf : Char -> Int
valueOf digit =
    let
        code =
            Char.toCode (Char.toLower digit)
    in
    if code >= 97 then
        code - 87

    else
        code - 48


{-| A number is its decimal digits here, the last first.
-}
timesSixteen : Int -> List Int -> List Int
timesSixteen carried number =
    case number of
        [] ->
            if carried == 0 then
                []

            else
                modBy 10 carried :: timesSixteen (carried // 10) []

        digit :: rest ->
            let
                sum =
                    digit * 16 + carried
            in
            modBy 10 sum :: timesSixteen (sum // 10) rest
