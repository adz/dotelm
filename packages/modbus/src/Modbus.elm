module Modbus exposing
    ( Device, device, waiting
    , readCoils, readInputs, readRegisters, readInputRegisters
    , writeCoils, writeRegisters
    , signed
    )

{-| Reads and writes equipment that speaks Modbus TCP: PLCs, I/O modules, drives and meters.

Addresses count from 0, as they travel. A manual that says 40001 means register 0, and 40011 register 10.

The connection is made when it is first needed and kept. After a failure the next call makes a new one. Calls to one
device take turns. A device that does not answer within 5 seconds is a failure.


# Devices

@docs Device, device, waiting


# Reading

@docs readCoils, readInputs, readRegisters, readInputRegisters


# Writing

@docs writeCoils, writeRegisters


# Numbers

@docs signed

-}

import Bitwise
import Connection.Kept as Kept
import Message exposing (Reader, Writer)
import Modbus.Messages as Messages exposing (Reason(..))
import Task exposing (Task)


type Device
    = Device { host : String, port_ : Int, unit : Int, patience : Int }


{-| `device "192.168.1.10" 502 1` is unit 1 at that address. The port is nearly always 502. A device with an address of
its own usually takes any unit; behind a gateway the unit says which one is meant.
-}
device : String -> Int -> Int -> Device
device host port_ unit =
    Device { host = host, port_ = port_, unit = unit, patience = 5000 }


{-| The device, with another time to wait for each answer, in milliseconds: `plc |> Modbus.waiting 500`.
-}
waiting : Int -> Device -> Device
waiting patience (Device at) =
    Device { at | patience = patience }


{-| Outputs that are on or off, as they are now: `readCoils plc address count`, at most 2000.
-}
readCoils : Device -> Int -> Int -> Task String (List Bool)
readCoils from address count =
    let
        asked =
            { address = address, count = count }

        meaning reply =
            case reply of
                Messages.ReadCoilsReplyBits bits ->
                    Ok (bitsIn count bits)

                Messages.ReadCoilsReplyRefused refused ->
                    Err refused.reason
    in
    exchange (reading address count)
        from
        (outside address count 2000)
        (Messages.writeReadCoils asked)
        (Messages.readReplyToReadCoils asked |> Message.map meaning)


{-| Inputs that are on or off, such as switches: at most 2000.
-}
readInputs : Device -> Int -> Int -> Task String (List Bool)
readInputs from address count =
    let
        asked =
            { address = address, count = count }

        meaning reply =
            case reply of
                Messages.ReadInputsReplyBits bits ->
                    Ok (bitsIn count bits)

                Messages.ReadInputsReplyRefused refused ->
                    Err refused.reason
    in
    exchange (reading address count)
        from
        (outside address count 2000)
        (Messages.writeReadInputs asked)
        (Messages.readReplyToReadInputs asked |> Message.map meaning)


{-| Holding registers, which can be written too: at most 125, each from 0 to 65535.
-}
readRegisters : Device -> Int -> Int -> Task String (List Int)
readRegisters from address count =
    let
        asked =
            { address = address, count = count }

        meaning reply =
            case reply of
                Messages.ReadRegistersReplyRegisters registers ->
                    Ok registers.values

                Messages.ReadRegistersReplyRefused refused ->
                    Err refused.reason
    in
    exchange (reading address count)
        from
        (outside address count 125)
        (Messages.writeReadRegisters asked)
        (Messages.readReplyToReadRegisters asked |> Message.map meaning)


{-| Input registers, such as measurements: at most 125, each from 0 to 65535.
-}
readInputRegisters : Device -> Int -> Int -> Task String (List Int)
readInputRegisters from address count =
    let
        asked =
            { address = address, count = count }

        meaning reply =
            case reply of
                Messages.ReadInputRegistersReplyRegisters registers ->
                    Ok registers.values

                Messages.ReadInputRegistersReplyRefused refused ->
                    Err refused.reason
    in
    exchange (reading address count)
        from
        (outside address count 125)
        (Messages.writeReadInputRegisters asked)
        (Messages.readReplyToReadInputRegisters asked |> Message.map meaning)


{-| Sets outputs from an address on, all in one request: at most 1968.
-}
writeCoils : Device -> Int -> List Bool -> Task String ()
writeCoils to address values =
    let
        count =
            List.length values

        asked =
            { address = address, count = count, packed = packed values }

        meaning reply =
            case reply of
                Messages.WriteCoilsReplyWritten _ ->
                    Ok ()

                Messages.WriteCoilsReplyRefused refused ->
                    Err refused.reason
    in
    exchange (writing address count)
        to
        (outside address count 1968)
        (Messages.writeWriteCoils asked)
        (Messages.readReplyToWriteCoils asked |> Message.map meaning)


{-| Sets holding registers from an address on, all in one request: at most 123, each from -32768 to 65535.
-}
writeRegisters : Device -> Int -> List Int -> Task String ()
writeRegisters to address values =
    let
        count =
            List.length values

        asked =
            { address = address, values = values |> List.map (modBy 65536) }

        meaning reply =
            case reply of
                Messages.WriteRegistersReplyWritten _ ->
                    Ok ()

                Messages.WriteRegistersReplyRefused refused ->
                    Err refused.reason
    in
    exchange (writing address count)
        to
        (firstOf (outside address count 123) (tooLarge values))
        (Messages.writeWriteRegisters asked)
        (Messages.readReplyToWriteRegisters asked |> Message.map meaning)


{-| A register as a number that can be negative: `signed 65535` is -1.
-}
signed : Int -> Int
signed register =
    if register >= 32768 then
        register - 65536

    else
        register


{-| Asks, once the request is known to be one that Modbus can carry.
-}
exchange : String -> Device -> Maybe String -> Writer -> Reader (Result Reason answer) -> Task String answer
exchange what (Device at) wrong request meaning =
    let
        framed =
            { transaction = 1, unit = at.unit, body = request } |> Messages.writeTcp identity

        named problem =
            "Modbus " ++ what ++ " at " ++ at.host ++ ":" ++ String.fromInt at.port_ ++ ": " ++ problem
    in
    (case ( firstOf (noUnit at.unit) wrong, framed ) of
        ( Just problem, _ ) ->
            Task.fail problem

        ( Nothing, Err problem ) ->
            Task.fail (Message.explain problem)

        ( Nothing, Ok bytes ) ->
            Kept.ask at.host at.port_ at.patience bytes (answerFrom at.unit meaning)
    )
        |> Task.mapError named


{-| A connection carries one request at a time, so each has the same number, and the answer must have it too.
-}
answerFrom : Int -> Reader (Result Reason answer) -> List Int -> Maybe (Result String answer)
answerFrom unit meaning bytes =
    case bytes |> Message.arriving (Messages.readTcp meaning) of
        Nothing ->
            Nothing

        Just (Err problem) ->
            Just (Err ("it sent something that is no answer to the request. " ++ problem))

        Just (Ok answer) ->
            if answer.transaction /= 1 || answer.unit /= unit then
                Just (Err "it answered another request")

            else
                Just (answer.body |> Result.mapError refusal)


refusal : Reason -> String
refusal reason =
    let
        code =
            " (exception " ++ String.fromInt (Messages.reasonToInt reason) ++ ")"
    in
    (case reason of
        NoSuchFunction ->
            "it cannot do that"

        NoSuchAddress ->
            "it has no such address"

        NoSuchValue ->
            "it does not take that value or count"

        Failed ->
            "it failed while doing it"

        Busy ->
            "it is busy"

        NoWay ->
            "the gateway cannot reach the unit"

        NoAnswer ->
            "the gateway cannot reach the unit"

        OtherReason _ ->
            "it refused"
    )
        ++ code


reading : Int -> Int -> String
reading address count =
    "reading " ++ String.fromInt count ++ " from " ++ String.fromInt address


writing : Int -> Int -> String
writing address count =
    "writing " ++ String.fromInt count ++ " to " ++ String.fromInt address


noUnit : Int -> Maybe String
noUnit unit =
    if unit < 0 || unit > 255 then
        Just ("there is no unit " ++ String.fromInt unit)

    else
        Nothing


outside : Int -> Int -> Int -> Maybe String
outside address count most =
    if count < 1 || count > most then
        Just ("one request takes 1 to " ++ String.fromInt most ++ " values, not " ++ String.fromInt count)

    else if address < 0 || address > 65536 - count then
        Just
            ("addresses are 0 to 65535, and this asks for "
                ++ String.fromInt count
                ++ " from "
                ++ String.fromInt address
            )

    else
        Nothing


tooLarge : List Int -> Maybe String
tooLarge values =
    values
        |> List.filter (\value -> value < -32768 || value > 65535)
        |> List.head
        |> Maybe.map (\value -> "a register holds -32768 to 65535, not " ++ String.fromInt value)


firstOf : Maybe problem -> Maybe problem -> Maybe problem
firstOf one other =
    case one of
        Just _ ->
            one

        Nothing ->
            other


{-| Eight in a byte, the lowest bit first.
-}
bitsIn : Int -> Messages.Bits -> List Bool
bitsIn count bits =
    bits.packed
        |> List.concatMap (\byte -> bitNumbers |> List.map (\bit -> modBy 2 (Bitwise.shiftRightBy bit byte) == 1))
        |> List.take count


packed : List Bool -> List Int
packed values =
    if List.isEmpty values then
        []

    else
        byteOf (List.take 8 values) :: packed (List.drop 8 values)


byteOf : List Bool -> Int
byteOf bits =
    bits
        |> List.foldr
            (\bit sum ->
                if bit then
                    sum * 2 + 1

                else
                    sum * 2
            )
            0


bitNumbers : List Int
bitNumbers =
    [ 0, 1, 2, 3, 4, 5, 6, 7 ]
