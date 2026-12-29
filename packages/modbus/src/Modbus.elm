module Modbus exposing
    ( Device, device, waiting
    , Input, input, inputRegister, Output, coil, register, asInput
    , read, map, map2, map3, map4, map5
    , Setting, set, write, writeInParts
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


# Names for addresses

Write each address once, beside its name, and use the names everywhere else:

    heater =
        Modbus.coil "heater" 0

    level =
        Modbus.inputRegister "level" 0

An input can only be read. The name in quotes is the one in messages about failures.

@docs Input, input, inputRegister, Output, coil, register, asInput


# Reading by name

@docs read, map, map2, map3, map4, map5


# Writing by name

@docs Setting, set, write, writeInParts


# Reading

@docs readCoils, readInputs, readRegisters, readInputRegisters


# Writing

@docs writeCoils, writeRegisters


# Numbers

@docs signed

-}

import Bitwise
import Connection.Kept as Kept
import Dict
import Message exposing (Reader, Writer)
import Modbus.Messages as Messages exposing (Reason(..))
import Modbus.Tags as Tags exposing (Kind(..), Request)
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


{-| Something to read, or several things together.
-}
type alias Input a =
    Tags.Input a


{-| An input that is on or off, such as a switch: `Modbus.input "stop button" 0`.
-}
input : String -> Int -> Input Bool
input =
    Tags.input Switch ((==) 1)


{-| An input register, such as a measurement. Use `Modbus.map Modbus.signed` for one that can be negative.
-}
inputRegister : String -> Int -> Input Int
inputRegister =
    Tags.input InputRegister identity


{-| Something to write, which can be read back too.
-}
type alias Output a =
    Tags.Output a


{-| An output that is on or off: `Modbus.coil "heater" 0`.
-}
coil : String -> Int -> Output Bool
coil =
    Tags.output Coil
        (\isOn ->
            if isOn then
                1

            else
                0
        )
        ((==) 1)


{-| A holding register: `Modbus.register "speed" 10`. It takes -32768 to 65535, and is read as 0 to 65535.
-}
register : String -> Int -> Output Int
register =
    Tags.output Register identity identity


{-| An output as something to read. Much equipment keeps its measurements in holding registers:
`Modbus.register "pressure" 20 |> Modbus.asInput`.
-}
asInput : Output a -> Input a
asInput (Tags.Output place _ meaning) =
    Tags.input place.kind meaning place.name place.address


{-| Reads all of an input. Neighbouring addresses of one kind travel in one request. Several requests go one after the
other, so what they bring can be some milliseconds apart.
-}
read : Device -> Input a -> Task String a
read from wanted =
    needs Connection
    let
        (Tags.Input places _) =
            wanted

        finish values =
            case Tags.value values wanted of
                Just found ->
                    Task.succeed found

                Nothing ->
                    Task.fail "Modbus: the device sent fewer values than were asked for"
    in
    places |> Tags.requests |> readAll from Dict.empty |> Task.andThen finish


readAll : Device -> Tags.Values -> List Request -> Task String Tags.Values
readAll from found requests =
    case requests of
        [] ->
            Task.succeed found

        request :: rest ->
            readOne from request
                |> Task.mapError (named request)
                |> Task.andThen (\words -> rest |> readAll from (Dict.union found (Tags.valuesFrom request words)))


readOne : Device -> Request -> Task String (List Int)
readOne from request =
    let
        count =
            List.length request.values

        bits =
            Task.map
                (List.map
                    (\isOn ->
                        if isOn then
                            1

                        else
                            0
                    )
                )
    in
    case request.kind of
        Coil ->
            readCoils from request.address count |> bits

        Switch ->
            readInputs from request.address count |> bits

        Register ->
            readRegisters from request.address count

        InputRegister ->
            readInputRegisters from request.address count


{-| Changes what is read, as in `Modbus.inputRegister "temperature" 1 |> Modbus.map Modbus.signed`.
-}
map : (a -> b) -> Input a -> Input b
map change (Tags.Input places meaning) =
    Tags.Input places (meaning >> Maybe.map change)


{-| Two inputs together, read with as few requests as there can be.
-}
map2 : (a -> b -> value) -> Input a -> Input b -> Input value
map2 =
    Tags.both


{-| Three inputs together:

    inputs =
        Modbus.map3 together level temperature stop

    together newLevel newTemperature isPressed =
        { level = newLevel, temperature = newTemperature, stopPressed = isPressed }

-}
map3 : (a -> b -> c -> value) -> Input a -> Input b -> Input c -> Input value
map3 combine a b c =
    map2 (<|) (map2 combine a b) c


{-| Four inputs together.
-}
map4 : (a -> b -> c -> d -> value) -> Input a -> Input b -> Input c -> Input d -> Input value
map4 combine a b c d =
    map2 (<|) (map3 combine a b c) d


{-| Five inputs together. For more, put some into a record of their own first.
-}
map5 : (a -> b -> c -> d -> e -> value) -> Input a -> Input b -> Input c -> Input d -> Input e -> Input value
map5 combine a b c d e =
    map2 (<|) (map4 combine a b c d) e


{-| What an output shall be.
-}
type alias Setting =
    Tags.Setting


{-| `heater |> Modbus.set True`.
-}
set : a -> Output a -> Setting
set =
    Tags.set


{-| Writes all settings in one request, so the device gets all of them or none:

    Modbus.write plc
        [ heater |> Modbus.set outputs.heater
        , inlet |> Modbus.set outputs.inlet
        ]

It fails and sends nothing when their addresses are not neighbours of one kind, or when two of them have the same one.

-}
write : Device -> List Setting -> Task String ()
write to settings =
    needs Connection
    case Tags.parts settings of
        first :: second :: _ ->
            Task.fail
                ("Modbus: "
                    ++ names first
                    ++ " and "
                    ++ names second
                    ++ " do not fit into one request, so nothing was written. "
                    ++ "Modbus.writeInParts writes them one after the other"
                )

        _ ->
            writeInParts to settings


{-| Writes settings with as many requests as they need, one after the other: coils first, then registers, each in the
order of their addresses. When one fails, those before it stay written.
-}
writeInParts : Device -> List Setting -> Task String ()
writeInParts to settings =
    needs Connection
    case Tags.twice settings of
        Just ( one, other ) ->
            Task.fail
                ("Modbus: "
                    ++ shown one
                    ++ " and "
                    ++ shown other
                    ++ " are the same address, so nothing was written"
                )

        Nothing ->
            settings |> Tags.parts |> writeAll to


writeAll : Device -> List Request -> Task String ()
writeAll to requests =
    case requests of
        [] ->
            Task.succeed ()

        request :: rest ->
            writeOne to request |> Task.mapError (named request) |> Task.andThen (\_ -> writeAll to rest)


writeOne : Device -> Request -> Task String ()
writeOne to request =
    let
        words =
            request.values |> List.map .value
    in
    if request.kind == Coil then
        writeCoils to request.address (words |> List.map ((==) 1))

    else
        writeRegisters to request.address words


named : Request -> String -> String
named request problem =
    names request ++ ": " ++ problem


names : Request -> String
names request =
    let
        all =
            request.values |> List.map .place

        others =
            List.length all - 3
    in
    (all |> List.take 3 |> List.map shown |> String.join ", ")
        ++ (if others > 0 then
                " and " ++ String.fromInt others ++ " more"

            else
                ""
           )


shown : Tags.Place -> String
shown place =
    let
        kind =
            case place.kind of
                Coil ->
                    "coil "

                Switch ->
                    "input "

                Register ->
                    "register "

                InputRegister ->
                    "input register "
    in
    place.name ++ " (" ++ kind ++ String.fromInt place.address ++ ")"


{-| Outputs that are on or off, as they are now: `readCoils plc address count`, at most 2000.
-}
readCoils : Device -> Int -> Int -> Task String (List Bool)
readCoils from address count =
    needs Connection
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
    needs Connection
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
    needs Connection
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
    needs Connection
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
    needs Connection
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
    needs Connection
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
signed word =
    if word >= 32768 then
        word - 65536

    else
        word


{-| Asks, once the request is known to be one that Modbus can carry.
-}
exchange : String -> Device -> Maybe String -> Writer -> Reader (Result Reason answer) -> Task String answer
exchange what (Device at) wrong request meaning =
    let
        framed =
            { transaction = 1, unit = at.unit, body = request } |> Messages.writeTcp identity

        placed problem =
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
        |> Task.mapError placed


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
