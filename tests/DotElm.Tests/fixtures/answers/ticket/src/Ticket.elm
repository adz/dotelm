module Ticket exposing (Event(..), Policy, Ticket, new, step)


type alias Policy =
    { maxReopens : Int }


type Ticket =
    invariant (Ticket t) -> t.reopened >= 0 && t.reopened <= t.policy.maxReopens
    | Ticket { state : State, reopened : Int, policy : Policy }


type State
    = Open
    | Waiting
    | Closed


type Event
    = Reply
    | Resolve
    | Reopen


new : Policy -> Maybe Ticket
new policy =
    if policy.maxReopens >= 0 then
        Just (Ticket { state = Open, reopened = 0, policy = policy })

    else
        Nothing


step : Event -> Ticket -> Ticket
step event (Ticket t) =
    case ( t.state, event ) of
        ( Open, Reply ) ->
            Ticket { t | state = Waiting }

        ( Waiting, Reply ) ->
            Ticket { t | state = Open }

        ( _, Resolve ) ->
            Ticket { t | state = Closed }

        ( Closed, Reopen ) ->
            if t.reopened < t.policy.maxReopens then
                Ticket { t | state = Open, reopened = t.reopened + 1 }

            else
                Ticket t

        _ ->
            Ticket t
