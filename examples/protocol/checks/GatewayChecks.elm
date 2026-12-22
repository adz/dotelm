module GatewayChecks exposing (everyQuestionEndsOnce)

import Gateway exposing (Action(..), Event(..), Question, State(..))


{-| Whoever is waiting before a step is still waiting after it, or was answered or let go, once. Holds for any question.
-}
everyQuestionEndsOnce : Question -> Event -> State -> Bool
everyQuestionEndsOnce question event state =
    let
        ( after, actions ) =
            Gateway.next event state
    in
    if event == Gone question then
        waiting question after == 0 && ended question actions == 0

    else
        (waiting question state + asks question event)
            == (waiting question after + ended question actions)


waiting : Question -> State -> Int
waiting question state =
    case state of
        Idle ->
            0

        Settling held ->
            one (held == question)

        ReadingSensor held ->
            one (held == question)


asks : Question -> Event -> Int
asks question event =
    case event of
        Asked new _ ->
            one (new == question)

        _ ->
            0


ended : Question -> List Action -> Int
ended question actions =
    case actions of
        [] ->
            0

        action :: rest ->
            ends question action + ended question rest


ends : Question -> Action -> Int
ends question action =
    case action of
        Answer answered _ ->
            one (answered == question)

        LetGo dropped _ ->
            one (dropped == question)

        _ ->
            0


one : Bool -> Int
one yes =
    if yes then
        1

    else
        0
