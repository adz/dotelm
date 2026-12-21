module First exposing (firstInt, same)


firstInt : List Int -> Maybe Int
firstInt items =
    ensures result /= Nothing
    List.head items


same : a -> a
same value =
    ensures result == value
    value
