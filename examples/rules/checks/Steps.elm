module Steps exposing (closedStaysClosed, conserved, consistent, counterRises, idsStayKnown, requestsMatch)

import Step exposing (Id(..), Model, Msg(..), Request(..))


small n =
    n >= 0 && n <= 100


valid model =
    small model.count && small model.left && small model.right && small model.units && model.cents == model.units * 100


closedStaysClosed : Msg -> Model -> Bool
closedStaysClosed message model =
    not (valid model) || not model.closed || (Tuple.first (Step.step message model)).closed


counterRises : Msg -> Model -> Bool
counterRises message model =
    not (valid model) || (Tuple.first (Step.step message model)).count >= model.count


conserved : Msg -> Model -> Bool
conserved message model =
    if valid model then
        let
            next =
                Tuple.first (Step.step message model)
        in
        next.left + next.right == model.left + model.right

    else
        True


consistent : Msg -> Model -> Bool
consistent message model =
    if valid model then
        let
            next =
                Tuple.first (Step.step message model)
        in
        next.cents == next.units * 100

    else
        True


idsStayKnown : Id -> { selected : List Id, catalog : List Id } -> Bool
idsStayKnown added registry =
    if List.all (\id -> List.member id registry.catalog) registry.selected then
        let
            next =
                { selected = added :: registry.selected, catalog = added :: registry.catalog }
        in
        List.all (\id -> List.member id next.catalog) next.selected

    else
        True


requestsMatch : Msg -> Model -> Bool
requestsMatch message model =
    if valid model then
        case message of
            Close ->
                Tuple.second (Step.step message model) == ClosedRequested

            Add id ->
                Tuple.second (Step.step message model) == AddedRequested id

            _ ->
                Tuple.second (Step.step message model) == NothingRequested

    else
        True
