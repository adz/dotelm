module Sample exposing (..)


clamp : Int -> Int
clamp number =
    ensures result >= 0
    if number < 0 then
        0

    else
        number


ordered : Int -> Int -> Bool
ordered first second =
    (first <= second && second <= first) == (first == second)


bounded : Int -> Bool
bounded number =
    if number >= -10 && number <= 10 then
        number + 1 > number - 1

    else
        True


select : Bool -> Int -> Int -> Int
select flag first second =
    if flag then
        first

    else
        second


selection : Bool -> Int -> Int -> Bool
selection flag first second =
    select flag first second
        == (if flag then
                first

            else
                second
           )


maybe : Maybe Int -> Bool
maybe value =
    case value of
        Nothing ->
            True

        Just number ->
            number == number


resultLaw : Result Int Int -> Bool
resultLaw value =
    case value of
        Err problem ->
            problem == problem

        Ok number ->
            number == number


record : { first : Int, second : Int } -> Bool
record value =
    let
        changed =
            { value | first = value.second, second = value.first }
    in
    changed.first == value.second && changed.second == value.first


list : List Int -> Bool
list values =
    case values of
        [] ->
            True

        first :: rest ->
            first == first && list rest
