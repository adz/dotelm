module Rule exposing (Rule, check)


type alias Rule a =
    a -> Bool


check : List (Rule a) -> a -> Maybe a
check rules value =
    if List.all (\rule -> rule value) rules then
        Just value

    else
        Nothing
