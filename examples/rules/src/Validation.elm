module Validation exposing (check)


check : List (value -> Bool) -> value -> Maybe value
check predicates value =
    if List.all (\predicate -> predicate value) predicates then
        Just value

    else
        Nothing
