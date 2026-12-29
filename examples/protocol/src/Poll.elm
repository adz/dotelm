module Poll exposing (Action(..), Event(..), Fault(..), State(..), next)

{-| Asks a device for three registers every second.
-}

import Modbus.ReadHoldingRegisters exposing (Registers, Request)
import Modbus.Reply exposing (Reason, Reply(..))
import Wire exposing (Problem)


type State
    = Resting
    | Waiting { asked : Request, tries : Int }


type Event
    = EverySecond
    | Arrived (Reply Registers)
    | Garbled Problem
    | TimeUp
    | Disconnected


type Action
    = Ask { request : Request, within : Int }
    | Publish (List Int)
    | Report Fault


type Fault
    = NoAnswer
    | Unreadable Problem
    | DeviceRefused Reason
    | ConnectionLost


next : Event -> State -> ( State, List Action )
next event state =
    returns ( after, _ )
    ensures event /= Disconnected || after == Resting
    case ( event, state ) of
        ( EverySecond, Resting ) ->
            ask { address = 107, count = 3 } 1

        ( Arrived (Answered registers), Waiting _ ) ->
            ( Resting, [ Publish registers.values ] )

        ( Arrived (Refused reason), Waiting _ ) ->
            ( Resting, [ Report (DeviceRefused reason) ] )

        ( Garbled problem, Waiting { asked, tries } ) ->
            askAgain asked tries (Unreadable problem)

        ( TimeUp, Waiting { asked, tries } ) ->
            askAgain asked tries NoAnswer

        ( Disconnected, _ ) ->
            ( Resting, [ Report ConnectionLost ] )

        ( EverySecond, Waiting _ ) ->
            ( state, [] )

        ( _, Resting ) ->
            ( Resting, [] )


ask : Request -> Int -> ( State, List Action )
ask request tries =
    ( Waiting { asked = request, tries = tries }
    , [ Ask { request = request, within = 500 } ]
    )


askAgain : Request -> Int -> Fault -> ( State, List Action )
askAgain request tries fault =
    if tries < 3 then
        ask request (tries + 1)

    else
        ( Resting, [ Report fault ] )
