module Modbus.Reply exposing (Reply(..))


type Reply answer
    = Answered answer
    | Refused Int
