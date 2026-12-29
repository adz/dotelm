module ModbusTests exposing (suite)

import Expect
import Gateway exposing (Question(..))
import Modbus.ReadHoldingRegisters as Registers
import Modbus.Reply exposing (Reason(..), Reply(..))
import Modbus.Serial as Serial
import Poll
import Test exposing (Test, describe, test)
import Wire


asked : Registers.Request
asked =
    { address = 107, count = 3 }


{-| The answer in the Modbus specification, section 6.3.
-}
answer : List Int
answer =
    [ 0x03, 0x06, 0x02, 0x2B, 0x00, 0x00, 0x00, 0x64 ]


suite : Test
suite =
    describe "Modbus"
        [ test "a request on a serial line" <|
            \_ ->
                Serial.write 17 (Registers.writeRequest asked)
                    |> Expect.equal [ 0x11, 0x03, 0x00, 0x6B, 0x00, 0x03, 0x76, 0x87 ]
        , test "a request can be read again" <|
            \_ -> Registers.writeRequest asked |> Wire.read Registers.readRequest |> Expect.equal (Ok asked)
        , test "the answer of the specification" <|
            \_ ->
                answer
                    |> Wire.read (Registers.readReply asked)
                    |> Expect.equal (Ok (Answered { values = [ 555, 0, 100 ] }))
        , test "an answer is written as it is read" <|
            \_ -> Registers.writeReply (Answered { values = [ 555, 0, 100 ] }) |> Expect.equal answer
        , test "a refusal on a serial line" <|
            \_ ->
                Serial.read (Registers.readReply asked) [ 0x11, 0x83, 0x02, 0xC1, 0x34 ]
                    |> Expect.equal (Ok { unit = 17, body = Refused IllegalAddress })
        , test "a changed byte is noticed" <|
            \_ ->
                Serial.read (Registers.readReply asked) [ 0x11, 0x83, 0x03, 0xC1, 0x34 ]
                    |> Expect.equal (Err { field = "crc", at = 3, found = "another checksum" })
        , test "an answer to another question" <|
            \_ ->
                answer
                    |> Wire.read (Registers.readReply { asked | count = 2 })
                    |> Expect.equal (Err { field = "bytes", at = 1, found = "6" })
        , test "three times without an answer" <|
            \_ ->
                run Poll.next [ Poll.EverySecond, Poll.TimeUp, Poll.TimeUp, Poll.TimeUp ] Poll.Resting
                    |> Expect.equal
                        ( Poll.Resting
                        , List.repeat 3 (Poll.Ask { request = asked, within = 500 }) ++ [ Poll.Report Poll.NoAnswer ]
                        )
        , test "the last fault is the one that is reported" <|
            \_ ->
                let
                    problem =
                        { field = "crc", at = 9, found = "another checksum" }

                    ( _, done ) =
                        run Poll.next [ Poll.EverySecond, Poll.TimeUp, Poll.TimeUp, Poll.Garbled problem ] Poll.Resting
                in
                done
                    |> List.drop 3
                    |> Expect.equal [ Poll.Report (Poll.Unreadable problem) ]
        , test "a sensor that is too slow gets no answer" <|
            \_ ->
                run Gateway.next
                    [ Gateway.Asked (Question 1) { address = 0, count = 1 }, Gateway.TimeUp, Gateway.TimeUp ]
                    Gateway.Idle
                    |> Expect.equal
                        ( Gateway.Idle
                        , [ Gateway.Wait 50
                          , Gateway.ReadSensor { within = 200 }
                          , Gateway.LetGo (Question 1) "the sensor was too slow"
                          ]
                        )
        , test "a second question while the sensor is read" <|
            \_ ->
                run Gateway.next
                    [ Gateway.Asked (Question 1) { address = 0, count = 1 }
                    , Gateway.TimeUp
                    , Gateway.Asked (Question 2) asked
                    , Gateway.Sensor 42
                    ]
                    Gateway.Idle
                    |> Expect.equal
                        ( Gateway.Idle
                        , [ Gateway.Wait 50
                          , Gateway.ReadSensor { within = 200 }
                          , Gateway.Answer (Question 2) (Refused DeviceBusy)
                          , Gateway.Answer (Question 1) (Answered { values = [ 42 ] })
                          ]
                        )
        ]


run : (event -> state -> ( state, List action )) -> List event -> state -> ( state, List action )
run next events start =
    events
        |> List.foldl
            (\event ( state, before ) ->
                let
                    ( after, actions ) =
                        next event state
                in
                ( after, before ++ actions )
            )
            ( start, [] )
