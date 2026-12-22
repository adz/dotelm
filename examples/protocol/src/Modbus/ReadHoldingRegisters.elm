module Modbus.ReadHoldingRegisters exposing (Registers, Request, readReply, readRequest, writeReply, writeRequest)

import Modbus.Reply exposing (Reply(..))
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
    Wire.exactly "function" 0x03 (Wire.u8 "function")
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
                ++ List.concatMap Wire.write16 registers.values

        Refused reason ->
            Wire.write8 0x83 ++ Wire.write8 reason


readReply : Request -> Reader (Reply Registers)
readReply asked =
    Wire.u8 "function"
        |> Wire.andThen
            (\function ->
                case function of
                    0x03 ->
                        Wire.map Answered (registersFor asked)

                    0x83 ->
                        Wire.map Refused (Wire.u8 "reason")

                    _ ->
                        Wire.fail "function" function
            )


registersFor : Request -> Reader Registers
registersFor asked =
    Wire.exactly "bytes" (asked.count * 2) (Wire.u8 "bytes")
        |> Wire.andThen (\_ -> Wire.repeat asked.count (Wire.u16 "values"))
        |> Wire.map Registers
