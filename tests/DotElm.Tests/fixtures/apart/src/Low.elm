module Low exposing (atLeast, count, joined, positive, smaller)


smaller : Int -> Int -> Int
smaller one other =
    if one < other then
        one

    else
        other


atLeast : Int -> Int -> Int
atLeast least given =
    if given < least then
        least

    else
        given


count : List Int -> Int
count items =
    case items of
        [] ->
            0

        _ :: rest ->
            1 + count rest


joined : List Int -> List Int -> List Int
joined first second =
    case first of
        [] ->
            second

        item :: rest ->
            item :: joined rest second


positive : List Int -> Bool
positive items =
    case items of
        [] ->
            True

        item :: rest ->
            item > 0 && positive rest
