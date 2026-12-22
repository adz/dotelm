module Gateway exposing (Action(..), Event(..), Question(..), State(..), next)

{-| Answers as a Modbus device with one register. Its value comes from a sensor, which first needs time to settle.
-}

import Modbus.ReadHoldingRegisters exposing (Registers, Request)
import Modbus.Reply exposing (Reply(..))


{-| Someone who asked and has not been answered. Only the driver makes one.
-}
type Question
    = Question Int


type State
    = Idle
    | Settling Question
    | ReadingSensor Question


type Event
    = Asked Question Request
    | TimeUp
    | Sensor Int
    | Gone Question


type Action
    = Wait Int
    | ReadSensor { within : Int }
    | Answer Question (Reply Registers)
    | LetGo Question String


next : Event -> State -> ( State, List Action )
next event state =
    case ( event, state ) of
        ( Asked question request, Idle ) ->
            if request == { address = 0, count = 1 } then
                ( Settling question, [ Wait 50 ] )

            else
                ( Idle, [ Answer question (Refused noSuchAddress) ] )

        ( Asked question _, _ ) ->
            ( state, [ Answer question (Refused busy) ] )

        ( TimeUp, Settling question ) ->
            ( ReadingSensor question, [ ReadSensor { within = 200 } ] )

        ( Sensor value, ReadingSensor question ) ->
            ( Idle, [ Answer question (Answered { values = [ value ] }) ] )

        ( TimeUp, ReadingSensor question ) ->
            ( Idle, [ LetGo question "the sensor was too slow" ] )

        ( Gone gone, Settling question ) ->
            hungUp gone question state

        ( Gone gone, ReadingSensor question ) ->
            hungUp gone question state

        _ ->
            ( state, [] )


hungUp : Question -> Question -> State -> ( State, List Action )
hungUp gone question state =
    if gone == question then
        ( Idle, [] )

    else
        ( state, [] )


noSuchAddress : Int
noSuchAddress =
    2


busy : Int
busy =
    6
