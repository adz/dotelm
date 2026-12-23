module Modbus.ReadHoldingRegisters exposing (Registers, Request, readReply, readRequest, writeReply, writeRequest)

import Modbus.Reply as Reply exposing (Reply(..))
import Wire exposing (Reader)


type alias Request =
    { address : Int, count : Int }


type alias Registers =
    { values : List Int }


writeRequest : Request -> List Int
writeRequest request =
    Wire.write8 0x03
        ++ Wire.write16 request.address
        ++ Wire.write16 request.count


readRequest : Reader Request
readRequest =
    Wire.u8 "function"
        |> Wire.exactly "function" 0x03
        |> Wire.andThen
            (\_ ->
                Wire.map2 Request
                    (Wire.u16 "address")
                    (Wire.u16 "count" |> Wire.range "count" 1 125)
            )


writeReply : Reply Registers -> List Int
writeReply reply =
    case reply of
        Answered registers ->
            Wire.write8 0x03
                ++ Wire.write8 (List.length registers.values * 2)
                ++ (registers.values |> List.concatMap Wire.write16)

        Refused reason ->
            Wire.write8 0x83 ++ Reply.writeReason reason


readReply : Request -> Reader (Reply Registers)
readReply asked =
    Wire.u8 "function"
        |> Wire.andThen
            (\function ->
                case function of
                    0x03 ->
                        registersFor asked.count |> Wire.map Answered

                    0x83 ->
                        Reply.readReason |> Wire.map Refused

                    _ ->
                        Wire.fail "function" function
            )


registersFor : Int -> Reader Registers
registersFor count =
    Wire.u8 "bytes"
        |> Wire.exactly "bytes" (count * 2)
        |> Wire.andThen (\_ -> Wire.u16 "values" |> Wire.repeat count)
        |> Wire.map Registers
